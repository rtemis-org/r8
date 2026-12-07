# test-166-entry-paths.R
# ::R8::
# 2026- EDG rtemis.org

# Each code of a change to the stored form, and of its refusal, on each path
# by which a value enters R8. A field takes a value at its struct's
# construction, at an enum variant's construction, at `$<-`, `[[<-`, and `[<-`,
# as a typed function's argument and result, and in `r8conform()`; a table's
# column at the table's construction, at `$<-`, in `r8set()`, in
# `r8convert()`, and in `r8to_raven(types = )`. A change of storage prints its
# message on every path but those that name the target type, `r8conform()`,
# `r8convert()`, and `r8to_raven(types = )`, which make it without one. A
# refusal holds on every path; the permission arguments of `r8conform()`,
# `r8set()`, `r8convert()`, and `r8to_raven()` lift theirs and state the
# change in a message.
# spec: R8/class-system#validation

# The outcome of `expr`: the codes of the changes that its messages state, the
# codes of the problems that refuse it, and its value.
outcome <- function(expr) {
  changes <- character()
  value <- tryCatch(
    withCallingHandlers(
      expr,
      r8_conversion = function(m) {
        changes <<- c(changes, m[["changes"]][["code"]])
        invokeRestart("muffleMessage")
      }
    ),
    error = identity
  )
  if (inherits(value, "error")) {
    refused <- value[["problems"]][["code"]]
    if (is.null(refused)) {
      refused <- class(value)[[1L]]
    }
    return(list(changes = changes, refused = refused, value = NULL))
  }
  list(changes = changes, refused = character(), value = value)
}

# The functions that take the permission arguments `permit`.
PERMITTING <- c("r8conform", "r8set", "r8convert", "r8to_raven")

# The outcome of `given` on each path into a field of `type`, from a value
# that holds `ok`; `permit` goes to `r8conform()`.
field_paths <- function(ns, type, given, ok, permit = list()) {
  t <- declare_in(ns, {
    list(
      S = new_struct("S", fields = list(f = type)),
      E = new_enum("E", variants = list(V = variant(fields = list(f = type)))),
      g = new_function(function(f = arg(type)) f, name = "g"),
      h = new_function(function() given, name = "h", return_type = type)
    )
  })
  x <- t$S(f = ok)
  list(
    construction = outcome(t$S(f = given)$f),
    variant = outcome(t$E@V(f = given)$f),
    `$<-` = outcome({
      x$f <- given
      x$f
    }),
    `[[<-` = outcome({
      x[["f"]] <- given
      x[["f"]]
    }),
    `[<-` = outcome({
      x["f"] <- list(given)
      x[["f"]]
    }),
    argument = outcome(t$g(given)),
    result = outcome(t$h()),
    r8conform = outcome(
      do.call(r8conform, c(list(list(f = given), t$S), permit))$f
    )
  )
}

# The outcome of `given` on each path into a column of `type`, from a table
# that holds `ok`; `permit` goes to `r8set()`, `r8convert()`, and
# `r8to_raven()`.
column_paths <- function(ns, type, given, ok, permit = list()) {
  Tb <- declare_in(ns, new_table_type("Tb", columns = list(k = type)))
  tb <- Tb(k = ok)
  frame <- data.frame(k = seq_along(given))
  frame$k <- given
  list(
    table = outcome(Tb(k = given)$k),
    `column $<-` = outcome({
      tb$k <- given
      tb$k
    }),
    r8set = outcome(do.call(r8set, c(list(tb, list(k = given)), permit))$k),
    r8convert = outcome(do.call(r8convert, c(list(frame, Tb), permit))$k),
    r8to_raven = outcome(
      do.call(r8to_raven, c(list(frame, types = list(k = type)), permit))$k
    )
  )
}

# Expects each path of `got` to have the outcome `expected` names: a change's
# code, "silent" for a change without a message, or "refused:<code>"; a path
# that is not refused stores `value`.
expect_paths <- function(got, expected, value) {
  expect_setequal(names(got), names(expected))
  for (path in names(expected)) {
    o <- got[[path]]
    e <- expected[[path]]
    if (startsWith(e, "refused:")) {
      expect_identical(
        o$refused,
        sub("refused:", "", e, fixed = TRUE),
        info = path
      )
      expect_identical(o$changes, character(), info = path)
    } else {
      expect_identical(o$refused, character(), info = path)
      expect_identical(
        o$changes,
        if (identical(e, "silent")) character() else e,
        info = path
      )
      expect_identical(o$value, value, info = path)
    }
  }
}

# The outcome `lax` on the paths that do not name the type, and `explicit` on
# those that do.
fields_expect <- function(lax, explicit = lax) {
  c(
    construction = lax,
    variant = lax,
    `$<-` = lax,
    `[[<-` = lax,
    `[<-` = lax,
    argument = lax,
    result = lax,
    r8conform = explicit
  )
}

columns_expect <- function(lax, explicit = lax, r8set = lax) {
  c(
    table = lax,
    `column $<-` = lax,
    r8set = r8set,
    r8convert = explicit,
    r8to_raven = explicit
  )
}

test_that("stored_as_integer: a whole double given for an integer", {
  expect_paths(
    field_paths("ep1", type_integer(), 2, 1L),
    fields_expect("stored_as_integer", "silent"),
    2L
  )
  expect_paths(
    column_paths("ep1", type_integer(), 2, 1L),
    columns_expect("stored_as_integer", "silent"),
    2L
  )
})

test_that("stored_as_double: an integer given for a double", {
  expect_paths(
    field_paths("ep2", type_double(), 2L, 1),
    fields_expect("stored_as_double", "silent"),
    2
  )
  expect_paths(
    column_paths("ep2", type_double(), 2L, 1),
    columns_expect("stored_as_double", "silent"),
    2
  )
})

test_that("stored_as_double: a date of integer storage", {
  given <- structure(18262L, class = "Date")
  ok <- as.Date("2019-12-31")
  expect_paths(
    field_paths("ep3", type_date(), given, ok),
    fields_expect("stored_as_double", "silent"),
    as.Date("2020-01-01")
  )
  expect_paths(
    column_paths("ep3", type_date(), given, ok),
    columns_expect("stored_as_double", "silent"),
    as.Date("2020-01-01")
  )
})

test_that("stored_as_double: a date-time of integer storage", {
  type <- type_posixct(zone = "UTC")
  given <- .POSIXct(1L, tz = "UTC")
  ok <- .POSIXct(0, tz = "UTC")
  expect_paths(
    field_paths("ep4", type, given, ok),
    fields_expect("stored_as_double", "silent"),
    .POSIXct(1, tz = "UTC")
  )
  expect_paths(
    column_paths("ep4", type, given, ok),
    columns_expect("stored_as_double", "silent"),
    .POSIXct(1, tz = "UTC")
  )
})

test_that("class_dropped and class_reordered: a date or a date-time of other classes", {
  # data.table's `IDate`, a subclass of `Date` held as integers.
  given <- structure(18262L, class = c("IDate", "Date"))
  ok <- as.Date("2019-12-31")
  expect_paths(
    field_paths("ep18", type_date(), given, ok),
    fields_expect("class_dropped", "silent"),
    as.Date("2020-01-01")
  )
  expect_paths(
    column_paths("ep18", type_date(), given, ok),
    columns_expect("class_dropped", "silent"),
    as.Date("2020-01-01")
  )
  type <- type_posixct(zone = "UTC")
  ok <- .POSIXct(0, tz = "UTC")
  for (classes in list(
    c("POSIXt", "POSIXct"),
    c("my_ct", "POSIXct", "POSIXt")
  )) {
    code <- if (length(classes) == 2L) "class_reordered" else "class_dropped"
    given <- structure(1, class = classes, tzone = "UTC")
    ns <- paste0("ep19", length(classes))
    expect_paths(
      field_paths(ns, type, given, ok),
      fields_expect(code, "silent"),
      .POSIXct(1, tz = "UTC")
    )
    expect_paths(
      column_paths(ns, type, given, ok),
      columns_expect(code, "silent"),
      .POSIXct(1, tz = "UTC")
    )
  }
})

test_that("class_dropped: a raven of data.table's dates states the class it drops", {
  frame <- data.frame(id = 1:2)
  frame$seen <- structure(c(20456L, 20458L), class = c("IDate", "Date"))
  expect_message(
    x <- r8to_raven(frame),
    paste0(
      "  `seen`: 2 dates of class \"IDate\", \"Date\" held as integers, ",
      "stored as doubles of class \"Date\" [class_dropped]"
    ),
    fixed = TRUE,
    class = "r8_conversion"
  )
  expect_identical(x$seen, as.Date(c(20456, 20458)))
})

test_that("nan_value: NaN in a date, a date-time, or a civil date-time", {
  cases <- list(
    list(type_date(), as.Date(NaN), as.Date("2020-01-01")),
    list(
      type_posixct(zone = "UTC"),
      .POSIXct(NaN, tz = "UTC"),
      .POSIXct(0, tz = "UTC")
    ),
    list(
      type_civil_datetime(),
      structure(NaN, class = "r8_civil_datetime"),
      structure(0, class = "r8_civil_datetime")
    )
  )
  for (i in seq_along(cases)) {
    ns <- paste0("ep20", i)
    type <- cases[[i]][[1L]]
    expect_paths(
      field_paths(ns, type, cases[[i]][[2L]], cases[[i]][[3L]]),
      fields_expect("refused:nan_value")
    )
    expect_paths(
      column_paths(ns, type, cases[[i]][[2L]], cases[[i]][[3L]]),
      columns_expect("refused:nan_value")
    )
  }
  # A raven's column given no type refuses it too, with the suggestion of
  # `NA`; a double's flag `nan = TRUE` admits no NaN of a date.
  e <- expect_error(
    r8to_raven(data.frame(seen = as.Date(c(0, NaN)))),
    class = "r8_error_value_problems"
  )
  expect_identical(e[["problems"]][["code"]], "nan_value")
  expect_match(conditionMessage(e), "x[is.nan(x)] <- NA", fixed = TRUE)
  expect_no_match(conditionMessage(e), "nan = TRUE", fixed = TRUE)
})

test_that("missing_value: a missing cell of a factor outside type_option()", {
  ok <- factor("ED", levels = c("ED", "ICU"))
  given <- factor(NA, levels = c("ED", "ICU"))
  types <- list(
    ep21d = type_factor(levels = c("ED", "ICU")),
    ep21o = type_factor_open()
  )
  for (ns in names(types)) {
    expect_paths(
      field_paths(ns, types[[ns]], given, ok),
      fields_expect("refused:missing_value")
    )
    expect_paths(
      column_paths(ns, types[[ns]], given, ok),
      columns_expect("refused:missing_value")
    )
  }
})

test_that("stored_as_map: a list given for a btree map of scalars", {
  expect_paths(
    field_paths("ep5", type_btree_map(type_double()), list(a = 1), c(a = 0)),
    fields_expect("stored_as_map", "silent"),
    c(a = 1)
  )
})

test_that("levels_order and levels_reordered: a factor's levels in another order", {
  type <- type_factor(c("lo", "hi"))
  given <- factor("hi", levels = c("hi", "lo"))
  ok <- factor("lo", levels = c("lo", "hi"))
  stored <- factor("hi", levels = c("lo", "hi"))
  expect_paths(
    field_paths("ep6", type, given, ok),
    fields_expect("refused:levels_order"),
    NULL
  )
  expect_paths(
    column_paths("ep6", type, given, ok),
    columns_expect("refused:levels_order"),
    NULL
  )
  permit <- list(reorder_levels = TRUE)
  expect_paths(
    field_paths("ep6p", type, given, ok, permit),
    fields_expect("refused:levels_order", "levels_reordered"),
    stored
  )
  expect_paths(
    column_paths("ep6p", type, given, ok, permit),
    columns_expect(
      "refused:levels_order",
      "levels_reordered",
      r8set = "levels_reordered"
    ),
    stored
  )
})

test_that("levels_undeclared and levels_absent hold under every permission", {
  type <- type_factor(c("lo", "hi"))
  ok <- factor("lo", levels = c("lo", "hi"))
  permit <- list(reorder_levels = TRUE)
  for (case in list(
    list(
      given = factor("lo", levels = c("lo", "mid", "hi")),
      code = "levels_undeclared"
    ),
    list(given = factor("lo", levels = "lo"), code = "levels_absent")
  )) {
    for (p in list(list(), permit)) {
      refused <- paste0("refused:", case$code)
      expect_paths(
        field_paths("ep7", type, case$given, ok, p),
        fields_expect(refused),
        NULL
      )
      expect_paths(
        column_paths("ep7", type, case$given, ok, p),
        columns_expect(refused),
        NULL
      )
    }
  }
})

test_that("not_microsecond and datetime_rounded: a date-time below the microsecond", {
  type <- type_posixct(zone = "UTC")
  given <- .POSIXct(0.1234567, tz = "UTC")
  ok <- .POSIXct(0, tz = "UTC")
  expect_paths(
    field_paths("ep8", type, given, ok),
    fields_expect("refused:not_microsecond"),
    NULL
  )
  expect_paths(
    column_paths("ep8", type, given, ok),
    columns_expect("refused:not_microsecond"),
    NULL
  )
  permit <- list(round_to_microsecond = TRUE)
  stored <- .POSIXct(0.123457, tz = "UTC")
  expect_paths(
    field_paths("ep8p", type, given, ok, permit),
    fields_expect("refused:not_microsecond", "datetime_rounded"),
    stored
  )
  expect_paths(
    column_paths("ep8p", type, given, ok, permit),
    columns_expect(
      "refused:not_microsecond",
      "datetime_rounded",
      r8set = "datetime_rounded"
    ),
    stored
  )
})

test_that("names_order and names_sorted: a btree map's names in another order", {
  expect_paths(
    field_paths(
      "ep9",
      type_btree_map(type_double()),
      c(b = 2, a = 1),
      c(a = 0)
    ),
    fields_expect("refused:names_order", "silent"),
    c(a = 1, b = 2)
  )
})

test_that("r_attributes and attributes_removed: attributes beyond the stored form", {
  type <- type_vec(type_double())
  expect_paths(
    field_paths("ep10", type, c(a = 1), 0),
    fields_expect("refused:r_attributes"),
    NULL
  )
  expect_paths(
    field_paths("ep10p", type, c(a = 1), 0, list(remove_attributes = TRUE)),
    fields_expect("refused:r_attributes", "attributes_removed"),
    1
  )
  expect_paths(
    column_paths("ep10", type_double(), structure(1, foo = "x"), 0),
    columns_expect("refused:r_attributes"),
    NULL
  )
})

test_that("r_attributes and attributes_removed: the names of a matrix's dimnames", {
  given <- matrix(1, 1, 1, dimnames = list(r = "a", c = "b"))
  expect_paths(
    field_paths("ep12", type_matrix(type = type_double()), given, matrix(0)),
    fields_expect("refused:r_attributes"),
    NULL
  )
  expect_paths(
    field_paths(
      "ep12p",
      type_matrix(type = type_double()),
      given,
      matrix(0),
      list(remove_attributes = TRUE)
    ),
    fields_expect("refused:r_attributes", "attributes_removed"),
    matrix(1, 1, 1, dimnames = list("a", "b"))
  )
  S <- declare_in(
    "ep12m",
    new_struct("S", fields = list(m = type_matrix(type = type_double())))
  )
  e <- tryCatch(S(m = given), error = identity)
  expect_match(
    conditionMessage(e),
    "Received:   the attribute \"names\" of \"dimnames\"",
    fixed = TRUE
  )
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the names of the dimnames with `names(dimnames(x)) <- NULL`"
  )
  m <- signaled(r8conform(list(m = given), S, remove_attributes = TRUE))
  expect_identical(m[[1L]]$changes$from, "names of dimnames")
})

test_that("r_attributes and attributes_removed: the Dimnames of a dgCMatrix", {
  skip_if_not_installed("Matrix")
  given <- Matrix::sparseMatrix(
    i = 1L,
    j = 1L,
    x = 2,
    dims = c(1L, 1L),
    dimnames = list("a", "b")
  )
  ok <- Matrix::sparseMatrix(i = 1L, j = 1L, x = 1, dims = c(1L, 1L))
  stored <- Matrix::sparseMatrix(i = 1L, j = 1L, x = 2, dims = c(1L, 1L))
  expect_paths(
    field_paths("ep13", type_sparse_matrix(), given, ok),
    fields_expect("refused:r_attributes"),
    NULL
  )
  expect_paths(
    field_paths(
      "ep13p",
      type_sparse_matrix(),
      given,
      ok,
      list(remove_attributes = TRUE)
    ),
    fields_expect("refused:r_attributes", "attributes_removed"),
    stored
  )
  S <- declare_in(
    "ep13m",
    new_struct("S", fields = list(m = type_sparse_matrix()))
  )
  e <- tryCatch(S(m = given), error = identity)
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the dimnames with `dimnames(x) <- NULL`"
  )
})

test_that("stored_as_double, r_attributes, and attributes_removed in a JSON value", {
  expect_paths(
    field_paths("ep14", type_json(), list(a = 1L, b = list(2L)), 0),
    fields_expect("stored_as_double", "silent"),
    list(a = 1, b = list(2))
  )
  named <- list(a = c(x = 1))
  expect_paths(
    field_paths("ep14n", type_json(), named, 0),
    fields_expect("refused:r_attributes"),
    NULL
  )
  expect_paths(
    field_paths(
      "ep14p",
      type_json(),
      named,
      0,
      list(remove_attributes = TRUE)
    ),
    fields_expect("refused:r_attributes", "attributes_removed"),
    list(a = 1)
  )
  S <- declare_in("ep14m", new_struct("S", fields = list(j = type_json())))
  e <- tryCatch(S(j = named), error = identity)
  expect_identical(e$problems$path, "/j/a")
  expect_identical(e$problems$where, "j[[\"a\"]]")
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the names with `unname(x)`"
  )
  # Each item of a JSON value is a problem of its own, at its place.
  e <- tryCatch(
    S(j = list(a = c(x = 1), b = list(1, structure(2, u = 1)))),
    error = identity
  )
  expect_identical(e$problems$path, c("/j/a", "/j/b/1"))
  expect_identical(e$problems$where, c("j[[\"a\"]]", "j[[\"b\"]][[2]]"))
  e <- tryCatch(r8conform(list(j = named), S), error = identity)
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the names with `remove_attributes = TRUE` in `r8conform()`"
  )
  # A factor or a date in a JSON value is another kind of object, which no
  # permission removes.
  for (item in list(factor("x"), as.Date("2020-01-01"))) {
    e <- tryCatch(
      r8conform(list(j = list(a = item)), S, remove_attributes = TRUE),
      error = identity
    )
    expect_identical(e$problems$code, "r_attributes")
    expect_identical(e$problems$path, "/j/a")
  }
})

# The forms of R's tables, built without their packages: a tibble, a grouped
# tibble, and a data.table with a key, each of the columns `a` and `b`.
plain_table <- function() data.frame(a = c(1, 2, 3), b = c("x", "y", "x"))
table_of_class <- function(class, ...) {
  structure(plain_table(), class = c(class, "data.frame"), ...)
}
tibble_form <- function() table_of_class(c("tbl_df", "tbl"))
grouped_form <- function() {
  groups <- structure(
    list(b = c("x", "y"), .rows = list(c(1L, 3L), 2L)),
    class = c("tbl_df", "tbl", "data.frame"),
    row.names = c(NA, -2L)
  )
  table_of_class(c("grouped_df", "tbl_df", "tbl"), groups = groups)
}
keyed_form <- function() {
  table_of_class("data.table", sorted = "a", index = integer())
}

test_that("stored_as_data_frame: a tibble or a data.table given for a table field", {
  type <- type_table(columns = list(a = type_double(), b = type_character()))
  ok <- data.frame(a = 0, b = "z")
  for (given in list(tibble_form(), grouped_form(), keyed_form())) {
    expect_paths(
      field_paths("ep15", type, given, ok),
      fields_expect("stored_as_data_frame", "silent"),
      plain_table()
    )
  }
  S <- declare_in("ep15m", new_struct("S", fields = list(t = type)))
  lines <- conversion_lines(S(t = grouped_form()))$lines
  expect_identical(
    lines,
    "  `t`: a grouped tibble stored as a data frame, its groups by `b` dropped [stored_as_data_frame]"
  )
  got <- conversion_lines(S(t = keyed_form()))
  expect_identical(
    got$lines,
    "  `t`: a data.table stored as a data frame, its key on `a` dropped [stored_as_data_frame]"
  )
  expect_setequal(
    names(attributes(got$value$t)),
    c("names", "class", "row.names")
  )
  m <- signaled(S(t = tibble_form()))
  expect_identical(
    unlist(m[[1L]]$changes[c("from", "to")], use.names = FALSE),
    c("tibble", "data frame")
  )
})

test_that("stored_as_data_frame: a raven that holds its vectors alone, given for a table field", {
  type <- type_table(columns = list(a = type_double(), b = type_character()))
  ok <- data.frame(a = 0, b = "z")
  expect_paths(
    field_paths("ep15r", type, r8to_raven(plain_table()), ok),
    fields_expect("stored_as_data_frame", "silent"),
    plain_table()
  )
  # A column type that the field declares, and a factor's type, which its
  # vector states, are no more than the data frame keeps.
  bounded <- type_table(
    columns = list(a = type_double(min = 0), b = type_character())
  )
  typed <- r8to_raven(plain_table(), types = list(a = type_double(min = 0)))
  expect_paths(
    field_paths("ep15b", bounded, typed, ok),
    fields_expect("stored_as_data_frame", "silent"),
    plain_table()
  )
  levels <- data.frame(f = factor(c("a", "b")))
  expect_paths(
    field_paths(
      "ep15f",
      type_table(columns = list(f = type_factor(levels = c("a", "b")))),
      r8to_raven(levels),
      data.frame(f = factor("a", levels = c("a", "b")))
    ),
    fields_expect("stored_as_data_frame", "silent"),
    levels
  )
  S <- declare_in("ep15m2", new_struct("S", fields = list(t = type)))
  expect_identical(
    conversion_lines(S(t = r8to_raven(plain_table())))$lines,
    "  `t`: a raven stored as a data frame [stored_as_data_frame]"
  )
})

test_that("table_field_metadata, table_field_type: a table value that holds more than its vectors, given for a table field", {
  type <- type_table(columns = list(a = type_double(), b = type_character()))
  ok <- data.frame(a = 0, b = "z")
  ruled <- r8to_raven(plain_table(), rules = list(rule(a > 0)))
  typed <- r8to_raven(plain_table(), types = list(a = type_double(min = 0)))
  given <- list(ruled = ruled, typed = typed)
  for (k in names(given)) {
    expect_paths(
      field_paths(paste0("ep15", k), type, given[[k]], ok),
      fields_expect("refused:table_field_metadata"),
      NULL
    )
  }
  Tb <- declare_in(
    "ep15n",
    new_table_type(
      "Tb",
      columns = list(a = type_double(), b = type_character())
    )
  )
  expect_paths(
    field_paths("ep15v", type, Tb(a = c(1, 2, 3), b = c("x", "y", "x")), ok),
    fields_expect("refused:table_field_type"),
    NULL
  )
  S <- declare_in("ep15m3", new_struct("S", fields = list(t = type)))
  e <- tryCatch(S(t = ruled), error = identity)
  expect_match(
    conditionMessage(e),
    "holds a rule, which a data frame of its columns does not keep; give `r8to_data_frame(x)`, or declare the field as a table type that states it",
    fixed = TRUE
  )
  Labs <- declare_in(
    "ep15l",
    new_table_type(
      "Labs",
      columns = list(
        sbp = type_double(min = 0),
        dbp = column(type_double(min = 0), unit = "mm[Hg]")
      )
    )
  )
  pressures <- type_table(
    columns = list(sbp = type_double(), dbp = type_double())
  )
  P <- declare_in("ep15p", new_struct("P", fields = list(t = pressures)))
  e <- tryCatch(
    P(t = r8to_raven(Labs(sbp = c(120, 135), dbp = c(80, 85)))),
    error = identity
  )
  expect_match(
    conditionMessage(e),
    "holds the facts of a column (`dbp`) and the types of 2 columns (`sbp`, `dbp`), which",
    fixed = TRUE
  )
  e <- tryCatch(S(t = Tb(a = 1, b = "x")), error = identity)
  expect_match(
    conditionMessage(e),
    "a value of the table type `ep15n::Tb` is given for a table field",
    fixed = TRUE
  )
})

test_that("r_attributes: an attribute or a class of no table, given for a table field", {
  type <- type_table(columns = list(a = type_double(), b = type_character()))
  ok <- data.frame(a = 0, b = "z")
  # An attribute that no table keeps, beside the form of a tibble: one
  # refusal, and no message of the form.
  given <- tibble_form()
  attr(given, "source") <- "visits.csv"
  expect_paths(
    field_paths("ep16", type, given, ok),
    fields_expect("refused:r_attributes"),
    NULL
  )
  expect_paths(
    field_paths("ep16p", type, given, ok, list(remove_attributes = TRUE)),
    fields_expect("refused:r_attributes", "attributes_removed"),
    plain_table()
  )
  # The same, beside the attributes of a table that readr read.
  read <- table_of_class(
    c("spec_tbl_df", "tbl_df", "tbl"),
    spec = list(),
    problems = list()
  )
  attr(read, "source") <- "visits.csv"
  expect_paths(
    field_paths("ep16r", type, read, ok),
    fields_expect("refused:r_attributes"),
    NULL
  )
  # A class of no table that a table field stores is another kind of object.
  other <- table_of_class("geo_frame")
  expect_paths(
    field_paths("ep16c", type, other, ok, list(remove_attributes = TRUE)),
    fields_expect("refused:r_attributes"),
    NULL
  )
  S <- declare_in("ep16m", new_struct("S", fields = list(t = type)))
  e <- tryCatch(S(t = given), error = identity)
  expect_match(
    conditionMessage(e),
    "Expected:   a value without attributes beyond those of its type",
    fixed = TRUE
  )
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "remove the attribute with `attr(x, \"source\") <- NULL`"
  )
  e <- tryCatch(S(t = other), error = identity)
  expect_identical(
    vapply(e$suggestions, `[[`, "", "text"),
    "keep the columns as a plain data frame with `as.data.frame(x)`"
  )
})

test_that("stored_as_data_frame: the tables of dplyr, readr, and data.table", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("readr")
  skip_if_not_installed("data.table")
  S <- declare_in(
    "ep17",
    new_struct(
      "S",
      fields = list(
        t = type_table(columns = list(a = type_double(), b = type_character()))
      )
    )
  )
  group_by <- getExportedValue("dplyr", "group_by")
  rowwise <- getExportedValue("dplyr", "rowwise")
  read_csv <- getExportedValue("readr", "read_csv")
  as_data_table <- getExportedValue("data.table", "as.data.table")
  setkey <- getExportedValue("data.table", "setkey")
  setindex <- getExportedValue("data.table", "setindex")
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("a,b", "1,x", "2,y", "3,x"), path)
  read <- read_csv(path, show_col_types = FALSE)
  dt <- as_data_table(plain_table())
  setindex(dt, b)
  setkey(dt, a)
  given <- list(
    read = read,
    grouped = group_by(read, b),
    rowwise = rowwise(read),
    dt = dt
  )
  forms <- c(
    read = "a tibble stored as a data frame",
    grouped = "a grouped tibble stored as a data frame, its groups by `b` dropped",
    rowwise = "a rowwise tibble stored as a data frame, its groups dropped",
    dt = "a data.table stored as a data frame, its key on `a` dropped"
  )
  for (k in names(given)) {
    got <- conversion_lines(S(t = given[[k]]))
    expect_identical(
      got$lines,
      paste0("  `t`: ", forms[[k]], " [stored_as_data_frame]"),
      info = k
    )
    expect_identical(got$value$t, plain_table(), info = k)
  }
  # The data.table given keeps its key and index.
  expect_identical(attr(dt, "sorted"), "a")
})

test_that("unknown_field and members_dropped: a member that is not a field", {
  S <- declare_in("ep11", new_struct("S", fields = list(f = type_double())))
  # The constructor's formals are the fields, so R refuses another argument.
  expect_error(S(f = 1, g = 2), "unused argument")
  x <- S(f = 1)
  expect_identical(
    outcome({
      x$g <- 2
      x
    })$refused,
    "r8_error_unknown_field"
  )
  expect_identical(
    outcome(r8conform(list(f = 1, g = 2), S))$refused,
    "unknown_field"
  )
  got <- outcome(r8conform(list(f = 1, g = 2), S, drop_members = TRUE))
  expect_identical(got$changes, "members_dropped")
  expect_identical(got$value, S(f = 1))
})
