# test-137-table.R
# ::R8::
# 2026- EDG rtemis.org

# Tables: the declaration of a table, its values, the operations on their columns
# and rows, documents, and saved values.

vitals <- function(ns) {
  declare_in(ns, {
    new_table_type(
      "Vitals",
      columns = list(
        age = column(type_double(min = 0), unit = "a", description = "Age"),
        sbp = type_double(min = 0, max = 400),
        grp = type_factor(c("a", "b"), allow_missing = TRUE)
      ),
      open = TRUE,
      rules = list(rule(age < 130, id = "OLD"))
    )
  })
}

cases <- function(n = 3L) {
  data.frame(
    sex = rep_len(c("f", "m"), n),
    sbp = 100 + seq_len(n),
    age = 30 + seq_len(n),
    grp = factor(rep_len(c("a", NA, "b"), n), levels = c("a", "b"))
  )
}

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

test_that("a table is declared, and its values hold its columns", {
  V <- vitals("tb1")
  expect_identical(
    format(V)[1:3],
    c(
      "<r8 table type tb1::Vitals v1>",
      "  age: double [0, Inf] (unit a)  # Age",
      "  sbp: double [0, 400]"
    )[1:3] |>
      (\(x) c(x[[1L]], format(V)[2:3]))()
  )
  expect_true("  and other columns" %in% format(V))
  v <- r8convert(cases(), V)
  # The declared columns first, in declaration order.
  expect_identical(names(v), c("age", "sbp", "grp", "sex"))
  expect_identical(class(v), c("tb1::Vitals", "r8_table", "r8_value"))
  expect_true(inherits(v, V))
  expect_identical(dim(v), c(3L, 4L))
  expect_identical(colnames(v), names(v))
  expect_identical(nrow(v), 3L)
  expect_identical(v$age, c(31, 32, 33))
  expect_identical(v[["sex"]], c("f", "m", "f"))
  expect_identical(
    vapply(v, function(x) class(x)[[1L]], ""),
    c(
      age = "numeric",
      sbp = "numeric",
      grp = "factor",
      sex = "character"
    )
  )
  # A data frame, a list, columns by name, and a value of another table.
  same <- list(
    do.call(V, as.list(cases())),
    V(
      sex = cases()$sex,
      sbp = cases()$sbp,
      age = cases()$age,
      grp = cases()$grp
    ),
    r8convert(r8to_raven(v), V),
    r8convert(r8to_raven(cases()), V)
  )
  for (x in same) {
    expect_identical(as.data.frame(x), as.data.frame(v))
  }
  expect_error(
    declare_in("tb1", {
      new_table_type("W", columns = list(x = type_vec(type_double())))
    }),
    class = "r8_error_declaration_failed"
  )
  expect_error(
    declare_in("tb1", {
      new_table_type("W", columns = list(x = field(type_double(), default = 1)))
    }),
    class = "r8_error_declaration_failed"
  )
})

test_that("each declaration of a table type names the other in its error", {
  # new_table_type() and type_table() are close names, for a type with a name
  # and one without.
  expect_error(
    new_table_type(list(id = type_integer())),
    class = "r8_error_table_type_name_missing"
  )
  expect_error(
    type_table("Labs", columns = list(id = type_integer())),
    class = "r8_error_type_table_named"
  )
})

test_that("a column of texts where numbers are declared names r8set_types()", {
  Type <- new_table_type("Doses", columns = list(mg = type_double()))
  expect_error(
    r8convert(data.frame(mg = c("40", "80")), Type),
    class = "r8_error_value_problems"
  )
  # A struct's field takes no such hint: r8set_types() converts tables.
  S <- new_struct("Dose", fields = list(mg = type_double()))
  expect_no_match(
    tryCatch(S(mg = "40"), error = conditionMessage),
    "r8set_types",
    fixed = TRUE
  )
})

test_that("construction checks a table against its declaration", {
  V <- vitals("tb2")
  d <- cases()
  with <- function(...) {
    d[names(list(...))] <- list(...)
    d
  }
  refuses(
    r8convert(with(age = c(1, -2, 3)), V),
    "value_problems"
  )
  refuses(r8convert(with(age = c(1, NA, 3)), V), "value_problems")
  refuses(r8convert(with(age = c(1, 2, 131)), V), "value_problems")
  refuses(r8convert(with(sbp = c("a", "b", "c")), V), "value_problems")
  refuses(r8convert(with(grp = factor(c("a", "c", "b"))), V), "value_problems")
  refuses(r8convert(d[c("age", "grp")], V), "value_problems")
  refuses(V(age = 1:2, sbp = 1, grp = factor(c("a", "b"))), "value_problems")
  refuses(V(1, 2), "column_without_name")
  refuses(V(age = 1, 2), "column_without_name")
  # A constructor takes the columns by name; a conversion takes a table.
  refuses(
    V(1:3),
    "raven_unnamed_column"
  )
  refuses(
    V(matrix(1:4, 2)),
    "raven_one_matrix"
  )
  refuses(V(d), "raven_one_table")
  refuses(V(r8to_raven(d)), "raven_one_table")
  refuses(Raven(iris), "raven_one_table")
  refuses(
    Raven(list(a = 1)),
    "raven_one_list"
  )
  expect_error(r8convert(1:3, V), class = "r8_error_from_impl_missing")
  refuses(
    r8convert(d[c("age", "grp")], V),
    "value_problems"
  )
  refuses(r8to_raven(mtcars), "rownames_refused")
  Closed <- declare_in("tb2", {
    new_table_type(
      "Closed",
      columns = list(x = column(type_integer(), unique = TRUE))
    )
  })
  refuses(Closed(x = 1:2, y = 1:2), "value_problems")
  refuses(Closed(x = c(1L, 1L)), "value_problems")
})

test_that("a table type converts a value that gives named columns", {
  V <- vitals("tb2c")
  d <- cases()
  v <- r8convert(d, V)
  expect_s3_class(v, "tb2c::Vitals")
  expect_identical(as.data.frame(v), as.data.frame(do.call(V, as.list(d))))
  # A value of another table, with the units of its extra columns.
  r <- r8set(r8to_raven(d), unit = c(sex = "1"))
  w <- r8convert(r, V)
  expect_identical(r8columns(w)$unit[[match("sex", names(w))]], "1")
  expect_identical(r8convert(v, V), v)
  expect_identical(r8convert(v, Raven), r8to_raven(v))
  # Every problem of the columns is in one error, as the constructor gives it.
  d$age[[2L]] <- -1
  d$sbp[[1L]] <- "a"
  e <- expect_error(r8convert(d, V), class = "r8_error_value_problems")
  expect_match(conditionMessage(e), "`age`: 1 value at row 2", fixed = TRUE)
  expect_match(conditionMessage(e), "`sbp`", fixed = TRUE)
  refuses(r8convert(mtcars, Raven), "rownames_refused")
  expect_output(print(r8converter(V)), "Methods for: R8::Tabular")
  skip_if_not_installed("data.table")
  dt <- data.table::as.data.table(cases())
  expect_identical(
    as.data.frame(r8convert(dt, V)),
    as.data.frame(r8convert(cases(), V))
  )
})

test_that("Tabular gives the columns of a class that another package implements", {
  op <- options(r8.namespace = "tbtab")
  on.exit(options(op))
  cols <- function(x) unclass(x)[["cols"]]
  impl(
    Tabular,
    target = host_class("my_frame", package = "tbtab"),
    methods = list(columns = cols)
  )
  x <- structure(
    list(cols = list(a = 1:2, b = c("x", "y"))),
    class = "my_frame"
  )
  expect_identical(
    as.data.frame(r8to_raven(x)),
    data.frame(a = 1:2, b = c("x", "y"))
  )
  # The class takes the default `to_raven`, whose rows are numbered 1:n.
  expect_identical(
    r8to_raven(x, rownames_to = "row"),
    Raven(row = 1:2, a = 1:2, b = c("x", "y"))
  )
  refuses(r8to_raven(x, rownames_to = "a"), "column_exists")
  expect_identical(r8check(x, rules = list(rule(a > 1)))$rules$failed, 1L)
  impl(
    Tabular,
    target = host_class("my_bad", package = "tbtab"),
    methods = list(columns = function(x) 1:2)
  )
  expect_error(
    r8to_raven(structure(list(), class = "my_bad")),
    class = "r8_error_tabular_columns_result"
  )
  expect_identical(do.call(Raven, list(a = 1:2)), Raven(a = 1:2))
})

test_that("r8to_raven() converts by the impl of From that is declared last", {
  declare_in("tbfrom", {
    From137 <- From(host_class("tbfrom137", package = "tbfrom"))
    converts <- function(value) {
      impl(
        From137,
        target = Raven,
        methods = list(from = function(x) Raven(a = value))
      )
    }
    x <- structure(list(), class = "tbfrom137")
    converts(1L)
    expect_identical(r8to_raven(x), Raven(a = 1L))
    converts(2L)
    expect_identical(r8to_raven(x), Raven(a = 2L))
    expect_identical(r8convert(x, Raven), Raven(a = 2L))
  })
})

test_that("an impl of From(Raven) converts every table", {
  declare_in("tbfrom2", {
    Tab <- new_table_type("Tab", columns = list(a = type_integer()))
    Size <- new_struct(
      "Size",
      fields = list(rows = type_integer(), from = type_character())
    )
    tab <- Tab(a = 1:3)
    # The refusal names the class of the table.
    e <- expect_error(
      r8convert(tab, Size),
      class = "r8_error_from_impl_missing"
    )
    expect_match(
      conditionMessage(e),
      "No conversion from a `tbfrom2::Tab` to `tbfrom2::Size` is declared.",
      fixed = TRUE
    )
    e <- expect_error(
      r8convert(r8to_raven(tab), Size),
      class = "r8_error_from_impl_missing"
    )
    expect_match(
      conditionMessage(e),
      "No conversion from a raven to `tbfrom2::Size` is declared.",
      fixed = TRUE
    )
    as_size <- r8converter(Size)
    implement(as_size, Raven) <- function(x) Size(rows = nrow(x), from = "any")
    expect_identical(r8convert(r8to_raven(tab), Size)$from, "any")
    expect_identical(r8convert(tab, Size), Size(rows = 3L, from = "any"))
    # The table's own type is nearer.
    implement(as_size, Tab) <- function(x) Size(rows = nrow(x), from = "Tab")
    expect_identical(r8convert(tab, Size)$from, "Tab")
    expect_identical(r8convert(r8to_raven(tab), Size)$from, "any")
  })
})

test_that("r8to_raven() of a named list makes the columns of a raven", {
  # The list's vectors are the columns, as Raven() takes them by name: R8's
  # impl of From("list") for Raven, which r8convert() calls as well.
  cols <- list(id = 1:3, dose = c(2.5, NA, 4), arm = factor(c("a", "b", "a")))
  expect_identical(
    r8to_raven(cols),
    Raven(id = 1:3, dose = c(2.5, NA, 4), arm = factor(c("a", "b", "a")))
  )
  expect_identical(r8to_raven(cols), do.call(Raven, cols))
  expect_identical(r8convert(cols, Raven), r8to_raven(cols))
  # A list of no elements is a raven of no columns and no rows.
  expect_identical(dim(r8to_raven(list())), c(0L, 0L))
  # The raven takes every argument of r8to_raven() in the one call.
  r <- r8to_raven(
    list(ratio = c(0.5, NA), grade = factor(c("b", "a"))),
    types = list(
      ratio = type_double(allow_missing = TRUE),
      grade = type_factor_open()
    ),
    rules = list(POSITIVE = rule(ratio > 0))
  )
  expect_identical(
    as.list(r8columns(r)[c("name", "type")]),
    list(
      name = c("ratio", "grade"),
      type = c("double or NA", "factor of any levels")
    )
  )
  expect_identical(names(r8rules(r)), "POSITIVE")
  # The rows are numbered 1:n for rownames_to.
  expect_identical(
    r8to_raven(list(a = c(4, 5)), rownames_to = "row"),
    Raven(row = 1:2, a = c(4, 5))
  )
  # A date-time below the microsecond is refused, and rounded under
  # round_to_microsecond, by r8to_raven() and r8convert() alike.
  ts <- list(t = as.POSIXct(1.0000004, tz = "UTC"))
  refuses(r8to_raven(ts), "value_problems")
  refuses(r8convert(ts, Raven), "value_problems")
  rounded <- as.POSIXct(1, tz = "UTC")
  expect_identical(
    r8to_raven(ts, round_to_microsecond = TRUE, verbosity = 0L)$t,
    rounded
  )
  expect_identical(
    r8convert(ts, Raven, round_to_microsecond = TRUE, verbosity = 0L)$t,
    rounded
  )
})

test_that("a retype of a raven checks what the new types add to the stored ones", {
  t <- as.POSIXct(c(0, 86400, NA), tz = "UTC")
  r <- Raven(id = 1:3, t = t, name = c("a", NA, "c"))
  # Missing cells, which the stored optional types admit, are refused by a
  # required type: of date-times held as whole seconds, and of texts.
  e <- refuses(
    r8to_raven(r, types = list(t = type_posixct(zone = "UTC"))),
    "value_problems"
  )
  expect_match(conditionMessage(e), "[missing_value]", fixed = TRUE)
  e <- refuses(
    r8to_raven(r, types = list(name = type_character())),
    "value_problems"
  )
  expect_match(conditionMessage(e), "[missing_value]", fixed = TRUE)
  # Another zone than the column's is refused without a read of its cells.
  refuses(
    r8to_raven(r, types = list(t = type_posixct(zone = "Asia/Tokyo"))),
    "value_problems"
  )
  full <- r8to_raven(r[1:2, ], types = list(t = type_posixct(zone = "UTC")))
  expect_identical(full$t, t[1:2])
  # Whole seconds within the range of the type are read in one scan; the
  # others are read one by one: fractions of a second, seconds beyond the
  # range, which are refused, and fractions below the microsecond, which are
  # refused. A NaN is a missing cell.
  edge <- as.POSIXct(c(4.5e9, -4.5e9, 0.5, NA), tz = "UTC")
  expect_identical(Raven(t = edge)$t, edge)
  e <- refuses(Raven(t = as.POSIXct(c(1, 4.6e9), tz = "UTC")), "value_problems")
  expect_match(conditionMessage(e), "[invalid_posixct]", fixed = TRUE)
  refuses(Raven(t = as.POSIXct(c(1, 1.0000004), tz = "UTC")), "value_problems")
  expect_message(
    r <- Raven(t = as.POSIXct(c(1, NaN), tz = "UTC")),
    "[stored_as_missing]",
    fixed = TRUE
  )
  expect_identical(as.numeric(r$t), c(1, NA))
})

test_that("r8to_raven() refuses a list that holds no columns each named once", {
  # Vectors of several lengths: each is refused with its length; none is
  # recycled.
  e <- refuses(
    r8to_raven(list(a = 1:3, b = 1:2, c = 1)),
    "value_problems"
  )
  expect_match(conditionMessage(e), "`b` [column_length]", fixed = TRUE)
  expect_match(conditionMessage(e), "`c` [column_length]", fixed = TRUE)
  expect_match(conditionMessage(e), "Received: length 2", fixed = TRUE)
  # A column of no kind of a column is placed at the column, as a length is.
  e <- refuses(r8to_raven(list(a = 1:2, b = list(1, 2))), "value_problems")
  expect_match(conditionMessage(e), "`b` [column_type]", fixed = TRUE)
  expect_identical(e$problems$path, "/b")
  expect_identical(
    conditionMessage(refuses(Raven(a = 1:2, b = list(1, 2)), "value_problems")),
    conditionMessage(e)
  )
  # A value without a method is refused with what converts to a raven, a named
  # list of columns among them.
  e <- refuses(r8to_raven(1), "method_missing")
  expect_match(
    e$expected,
    "a data frame, a named list of columns, or an R8 table",
    fixed = TRUE
  )
  # A name repeated.
  e <- refuses(r8to_raven(list(a = 1:2, a = 3:4)), "value_problems")
  expect_match(conditionMessage(e), "Two columns are named `a`", fixed = TRUE)
  # Elements without a name.
  e <- refuses(r8to_raven(list(1:2, 3:4)), "list_without_names")
  expect_identical(
    conditionMessage(e),
    paste0(
      "The elements of `x` have no names. [list_without_names]\n",
      "    Expected: a list of columns, each named once, such as list(a = 1:2, b = c(\"x\", \"y\"))\n",
      "    Received: a list of 2 elements"
    )
  )
  e <- refuses(r8to_raven(list(a = 1:2, 3:4, 5:6)), "list_without_names")
  expect_match(conditionMessage(e), "^Elements 2 and 3 of `x` have no name\\.")
  x <- list(a = 1:2, b = 3:4)
  names(x)[2L] <- NA_character_
  e <- refuses(r8to_raven(x), "list_without_names")
  expect_match(conditionMessage(e), "^Element 2 of `x` has no name\\.")
  # Records, such as a parser of JSON gives: a list of lists.
  records <- list(list(id = 1L, dose = 2.5), list(id = 2L, dose = 4))
  e <- refuses(r8to_raven(records), "list_of_records")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`x` is a list of records, not a list of columns. [list_of_records]\n",
      "    Expected: a list of columns, each named once, such as list(a = 1:2, b = c(\"x\", \"y\"))\n",
      "    Received: a list of 2 elements\n",
      "  Suggestion: give one column for each field, the vector of its values in every record"
    )
  )
  refuses(
    r8to_raven(list(a = list(1, 2), b = list(3, 4))),
    "list_of_records"
  )
  # One list among vectors is a column of another kind.
  e <- refuses(
    r8to_raven(list(a = 1:2, b = list(1, 2))),
    "value_problems"
  )
  expect_match(
    conditionMessage(e),
    "a POSIXct, or a date-time without a time zone (r8as_civil()), not a list.",
    fixed = TRUE
  )
})

test_that("r8to_raven() is the provided method of Tabular, and a list converts through From", {
  # A value of a type without an impl of Tabular and without an impl of From
  # to Raven has no method, as a provided method of a Rust trait serves the
  # trait's implementors alone. A list is no implementor: Tabular@columns
  # refuses it and suggests r8to_raven().
  expect_false(is_tabular(list(a = 1:2)))
  e <- refuses(Tabular@columns(list(a = 1:2)), "method_missing")
  expect_match(
    conditionMessage(e),
    "Suggestion: r8to_raven(list(a = 1:2)) converts a named list of columns to a raven",
    fixed = TRUE
  )
  e <- refuses(r8to_raven(1:3), "method_missing")
  expect_length(e[["suggestions"]], 0L)
  refuses(r8to_raven(matrix(1:4, 2)), "method_missing")
  refuses(r8to_raven(iris, "row"), "call_arguments_unmatched")
  refuses(r8to_raven(iris, reorder_levels = NA), "value_problems_argument")
})

test_that("a function of a table refuses a list and suggests r8to_raven()", {
  cols <- list(a = 1:2)
  e <- refuses(r8check(cols, rules = list(rule(a > 0))), "not_tabular")
  expect_match(
    conditionMessage(e),
    "Suggestion: r8to_raven(cols) makes a raven, an R8 table, of a named list of columns",
    fixed = TRUE
  )
  e <- refuses(r8filter(cols, rule(a > 0)), "not_r8_table")
  expect_match(
    conditionMessage(e),
    "Suggestion: r8to_raven(cols) makes",
    fixed = TRUE
  )
  e <- refuses(r8schema(cols), "not_schema")
  expect_match(
    conditionMessage(e),
    "Suggestion: r8schema(r8to_raven(cols)) gives the schema of its columns",
    fixed = TRUE
  )
  e <- refuses(r8to_json(cols), "not_json")
  expect_match(
    conditionMessage(e),
    "Suggestion: r8to_json(r8to_raven(cols)) writes it as a table",
    fixed = TRUE
  )
})

test_that("positions where names are taken find no method, whatever the table's expression", {
  e <- expect_error(
    r8select(Raven(a = 1, b = 2), 1:2),
    class = "r8_error_method_missing"
  )
  r <- Raven(a = 1, b = 2)
  e <- expect_error(
    r8select(r, 1:2),
    class = "r8_error_method_missing"
  )
  expect_match(
    conditionMessage(e),
    'positions 1 and 2 are the columns `a` and `b`: columns = c("a", "b")',
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "each() selects columns by name, base type, or pattern",
    fixed = TRUE
  )
})

test_that("Table admits a value of any table and nothing else", {
  # R8 implements Table for every table type through Raven, and no other
  # package implements it, so a parameter of type_dyn(Table) takes the values
  # of tables alone, and the function has a document form.
  t <- declare_in("tbtable", {
    P <- new_table_type("P", columns = list(age = type_double()))
    S <- new_struct("S", fields = list(a = type_double()))
    f <- new_function(
      "f",
      function(x = arg(type_dyn(Table))) class(x)[[1L]]
    )
    list(P = P, S = S, f = f)
  })
  f <- t[["f"]]
  expect_identical(f(t[["P"]](age = c(1, 2))), "tbtable::P")
  expect_identical(f(Raven(a = 1)), "R8::Raven")
  forged <- structure(list(), class = c("R8::Raven", "r8_table", "r8_value"))
  for (x in list(data.frame(a = 1), list(a = 1), t[["S"]](a = 1), forged)) {
    e <- expect_error(f(x), class = "r8_error_not_r8_table")
    expect_identical(e[["problems"]][["code"]], "not_implementor")
  }
  # `NULL` is no table: the argument is missing.
  e <- expect_error(f(NULL), class = "r8_error_value_problems_argument")
  expect_identical(e[["problems"]][["code"]], "missing_argument")
  # Only R8's impl for Raven: neither a struct nor the namespace's own table type.
  for (target in list(t[["S"]], t[["P"]], host_class("data.frame"))) {
    e <- expect_error(
      declare_in("tbtable", impl(Table, target = target)),
      class = "r8_declaration_error"
    )
    expect_match(conditionMessage(e), "[impl_sealed]", fixed = TRUE)
    expect_no_match(conditionMessage(e), "impl_orphan", fixed = TRUE)
  }
  # A value of an earlier declaration of its type.
  old <- t[["P"]](age = 1)
  declare_in(
    "tbtable",
    new_table_type("P", columns = list(age = type_integer()))
  )
  expect_error(f(old), class = "r8_error_value_problems_argument")
  schema <- gsub("[[:space:]]", "", r8to_json_schema(f))
  expect_true(grepl(
    '"x":{"type":"object","required":["$type"],"x-r8":{"dyn":"R8::Table"}}',
    schema,
    fixed = TRUE
  ))
  doc <- sprintf(
    '{"$function": "tbtable::f", "arguments": {"x": %s}}',
    r8to_json(t[["P"]](age = 1:2))
  )
  expect_identical(r8call_from_json(list(f), doc), "tbtable::P")
})

test_that("an extra column has any name and any of the column types", {
  r <- r8to_raven(
    data.frame(
      check.names = FALSE,
      `Age (years)` = c(1, NA, Inf),
      `if` = c(TRUE, NA, FALSE),
      Sepal.Length = c(NaN, 1, 2),
      `größe` = 1:3,
      s = c("x", NA, "y"),
      f = factor(c("u", NA, "v"), levels = c("v", "u"), ordered = TRUE),
      d = as.Date(c("2026-01-01", NA, "2026-02-01")),
      t = as.POSIXct(c(0, NA, 1.5), tz = "UTC")
    )
  )
  expect_identical(
    names(r),
    c("Age (years)", "if", "Sepal.Length", "größe", "s", "f", "d", "t")
  )
  expect_identical(r$`Age (years)`, c(1, NA, Inf))
  expect_identical(levels(r$f), c("v", "u"))
  expect_identical(r8from_json(Raven, r8to_json(r)), r)
  expect_identical(r8to_raven(iris)$Species, iris$Species)
  refuses(Raven(`$x` = 1), "value_problems")
  refuses(Raven(a = 1, a = 2), "value_problems")
  refuses(Raven(a = as.difftime(1, units = "hours")), "value_problems")
  refuses(Raven(a = structure(1, class = "integer64")), "value_problems")
  refuses(Raven(a = list(1)), "value_problems")
  refuses(Raven(a = 1i), "value_problems")
  refuses(Raven(a = as.POSIXlt("2026-01-01")), "value_problems")
  refuses(Raven(a = structure(1, label = "x")), "value_problems")
  expect_identical(dim(Raven()), c(0L, 0L))
  expect_identical(dim(r8to_raven(data.frame())), c(0L, 0L))
})

test_that("x[i, j] gives rows and columns, always as a table", {
  V <- vitals("tb3")
  v <- r8convert(cases(6L), V)
  d <- as.data.frame(v)
  same <- function(x, y) {
    row.names(y) <- NULL
    expect_identical(as.data.frame(x), y)
  }
  same(v[c(5, 1), ], d[c(5, 1), ])
  same(v[-(1:4), ], d[5:6, ])
  same(v[v$age > 33, ], d[d$age > 33, ])
  same(v[c(2L, 2L), ], d[c(2, 2), ])
  same(v[integer(), ], d[integer(), ])
  # Without a required column, the result is a raven, and says so.
  changed <- "r8_info_type_changed"
  expect_message(
    same(v[, c("age", "sex")], d[c("age", "sex")]),
    class = changed
  )
  expect_message(same(v[, c(1, 4)], d[c(1, 4)]), class = changed)
  # Without `age`, the result also leaves the rule `OLD`, and says so.
  expect_message(
    expect_message(same(v[, -1], d[-1]), class = "r8_rules"),
    class = changed
  )
  expect_message(
    expect_message(
      same(v[c("sex", "grp")], d[c("sex", "grp")]),
      class = "r8_rules"
    ),
    class = changed
  )
  expect_message(
    expect_message(
      same(v[2:3, "sbp"], d[2:3, "sbp", drop = FALSE]),
      class = "r8_rules"
    ),
    class = changed
  )
  same(v[,], d)
  same(v[], d)
  same(head(v, 2), d[1:2, ])
  same(head(v, -4), d[1:2, ])
  same(tail(v, 2), d[5:6, ])
  # The type stays where its columns do.
  expect_s3_class(v[1:2, ], "tb3::Vitals")
  expect_s3_class(v[, c("grp", "sbp", "age")], "tb3::Vitals")
  expect_message(r <- v[, c("age", "sex")], class = changed)
  expect_s3_class(r, "R8::Raven")
  refuses(v[7, ], "index_out_of_range")
  refuses(v[0, ], "index_out_of_range")
  refuses(v[c(1, NA), ], "index_na")
  refuses(v[1.5, ], "index_not_whole")
  refuses(v[c(-1, 1), ], "index_mixed_signs")
  refuses(v[c(TRUE, FALSE), ], "index_length")
  refuses(v["a", ], "not_row_index")
  refuses(v[, "agee"], "unknown_column")
  refuses(v[, 5], "index_out_of_range")
  refuses(v[, c(1, 1)], "index_repeated")
  refuses(v[1, 1, drop = TRUE], "drop_of_table")
  refuses(v$agee, "unknown_column")
})

test_that("x[[i]] of a table reads one column by its position", {
  v <- r8to_raven(data.frame(age = c(31, 32), sex = c("f", "m")))
  # The plain vector of the column, as by its name.
  expect_identical(v[[1]], v[["age"]])
  expect_identical(v[[2L]], v$sex)
  refuses(v[[3]], "index_out_of_range")
  refuses(v[[0]], "index_out_of_range")
  # One column is kept, never dropped: a negative position is out of range.
  refuses(v[[-1]], "index_out_of_range")
  refuses(v[[1.5]], "index_not_whole")
  refuses(v[[NA_real_]], "index_na")
  refuses(v[[NA_integer_]], "index_na")
  refuses(v[[Inf]], "index_not_whole")
  e <- expect_error(v[[3]], class = "r8_error_index_out_of_range")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`i` asks for column 3; the table has 2 columns. [index_out_of_range]\n",
      "    Expected: the name of a column or its whole position from 1 to 2\n",
      "    Received: 3"
    )
  )
  expect_identical(conditionCall(e), quote(v[[3]]))
  # Several positions, and indexes of another kind, are refused with the
  # call that reads several columns.
  e <- expect_error(v[[c(1, 2)]], class = "r8_error_not_by_name")
  expect_match(
    conditionMessage(e),
    "The column to read must be given by its name or its position. [not_by_name]",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "write v[, c(1, 2)]", fixed = TRUE)
  refuses(v[[TRUE]], "not_by_name")
  refuses(v[[factor("age")]], "not_by_name")
  # A column is replaced by its name.
  refuses(v[[1]] <- c(1, 2), "not_by_name")
  # A table of a declared type reads by position in the order of its
  # columns.
  Pair <- declare_in("tbpos", {
    new_table_type(
      "Pair",
      columns = list(x = type_integer(), y = type_double())
    )
  })
  p <- Pair(x = 1:2, y = c(0.5, 1.5))
  expect_identical(p[[2]], c(0.5, 1.5))
  # A struct value reads its fields by name alone.
  P <- declare_in("tbpos", {
    new_struct("P", fields = list(x = type_double()))
  })
  refuses(P(x = 1)[[1]], "not_by_name")
})

test_that("an unknown column names the nearest column by the edit distance of names", {
  r <- Raven(id = 1:2, age = c(40, 52), sex = c("f", "m"))
  refuses(
    r$agee,
    "unknown_column"
  )
  refuses(r$zz, "unknown_column")
  # Above 8 columns, the nearest alone, or the number of columns.
  wide <- do.call(
    Raven,
    stats::setNames(as.list(1:10), c("id", sprintf("lab_%02d", 1:9)))
  )
  refuses(wide$lab_1, "unknown_column")
  refuses(wide$di, "unknown_column")
})

test_that("a write replaces a column's cells; r8set() adds a column, and r8drop() removes one", {
  V <- vitals("tb4")
  v <- r8convert(cases(), V)
  u <- v
  u$age <- c(1, 2, 3)
  expect_identical(u$age, c(1, 2, 3))
  expect_identical(v$age, c(31, 32, 33))
  u <- r8set(u, list(new = c(TRUE, NA, FALSE)))
  expect_identical(names(u), c("age", "sbp", "grp", "sex", "new"))
  u[c("age", "new")] <- list(c(4, 5, 6), c(FALSE, FALSE, TRUE))
  expect_identical(u$age, c(4, 5, 6))
  u <- r8drop(u, c("new", "sex"))
  expect_identical(names(u), c("age", "sbp", "grp"))
  # A write keeps the column's type, and r8set() changes it through `types`.
  u <- r8set(u, list(x = 1:3))
  refuses(u$x <- letters[1:3], "value_problems")
  refuses(r8set(u, list(x = letters[1:3])), "value_problems")
  expect_identical(u$x, 1:3)
  u <- r8set(u, list(x = letters[1:3]), types = list(x = type_character()))
  expect_identical(u$x, letters[1:3])
  refuses(v$age <- c(1, 2, -3), "value_problems")
  refuses(v$age <- c(1, 2, 200), "value_problems")
  refuses(v$age <- 1, "value_problems")
  refuses(v$age <- NULL, "column_removed_by_write")
  refuses(v$sex <- NULL, "column_removed_by_write")
  refuses(v$nope <- NULL, "unknown_column")
  refuses(v$new <- 1:3, "column_added_by_write")
  refuses(v[c("age", "new")] <- list(1:3, 1:3), "column_added_by_write")
  refuses(v[c("age", "sex")] <- list(1:3, NULL), "column_removed_by_write")
  refuses(r8set(v, list(`$x` = 1:3)), "value_problems")
  refuses(v[1, ] <- 2, "cells_set_of_table")
  refuses(v[[1]] <- 2, "not_by_name")
  refuses(v[1] <- list(2), "not_by_name")
  expect_identical(v$age, c(31, 32, 33))
  expect_identical(names(v), c("age", "sbp", "grp", "sex"))
  Closed <- declare_in("tb4", {
    new_table_type(
      "Closed",
      columns = list(x = type_integer(), y = type_integer())
    )
  })
  z <- Closed(x = 1:2, y = 3:4)
  refuses(z$z <- 1:2, "column_added_by_write")
  refuses(r8set(z, list(z = 1:2)), "value_problems")
})

test_that("rbind() binds values of one table", {
  V <- vitals("tb5")
  v <- r8convert(cases(), V)
  b <- rbind(v, v[1, ], v[integer(), ])
  expect_s3_class(b, "tb5::Vitals")
  expect_identical(b$sex, c("f", "m", "f", "f"))
  expect_identical(b$grp, factor(c("a", NA, "b", "a"), levels = c("a", "b")))
  expect_identical(rbind(v), v)
  refuses(
    rbind(v, r8to_raven(cases())),
    "bind_type"
  )
  refuses(rbind(v, v[, 1:3]), "bind_columns")
  refuses(rbind(v, cases()), "rbind_of_table")
  a <- Raven(f = factor("a"))
  refuses(rbind(a, Raven(f = factor("b"))), "bind_column")
  for (pair in list(list(1, 1L), list(1L, 1), list(1L, 1.5))) {
    values <- lapply(pair, \(x) Raven(x = x))
    e <- refuses(do.call(rbind, values), "bind_column")
    bound <- do.call(
      rbind,
      lapply(values, \(x) suppressMessages(suggested(e, x)))
    )
    expect_identical(bound$x, as.numeric(unlist(pair)))
  }
  e <- refuses(rbind(Raven(x = 1), Raven(x = "a")), "bind_column")
  expect_no_match(conditionMessage(e), "Suggestion", fixed = TRUE)
  # The first difference refuses: the own rules before a column's type, and
  # a column's type before the levels of a later column.
  ruled <- r8to_raven(data.frame(x = 1L), rules = list(rule(x > 0L)))
  e <- refuses(rbind(Raven(x = 1), ruled), "bind_rules")
  # The core writes each value's rules in R's syntax.
  expect_match(conditionMessage(e), "rule 1: x > 0L", fixed = TRUE)
  e <- refuses(
    rbind(Raven(x = 1, f = factor("a")), Raven(x = 1L, f = factor("b"))),
    "bind_column"
  )
  expect_match(
    conditionMessage(e),
    "type_integer(allow_missing = TRUE)",
    fixed = TRUE
  )
  refuses(
    rbind(
      Raven(x = 1),
      r8set(Raven(x = 1), unit = c(x = "kg"))
    ),
    "bind_column"
  )
  U <- declare_in("tb5", {
    new_table_type(
      "U",
      columns = list(id = column(type_integer(), unique = TRUE))
    )
  })
  refuses(rbind(U(id = 1:2), U(id = 2:3)), "value_problems")
  expect_identical(rbind(U(id = 1:2), U(id = 3L))$id, 1:3)
  # The bounds of R's integers, in one wide range and in a narrow one.
  m <- .Machine$integer.max
  refuses(rbind(U(id = c(-m, m)), U(id = m)), "value_problems")
  refuses(rbind(U(id = c(m - 1L, m)), U(id = m)), "value_problems")
  expect_identical(rbind(U(id = -m), U(id = m))$id, c(-m, m))
  refuses(U(id = 1:2)[c(1, 1), ], "value_problems")
  # A raven keeps the mark until r8set() removes it.
  r <- r8to_raven(U(id = 1:2))
  refuses(r[c(1, 1), ], "value_problems")
  r <- r8set(r, unique = c(id = FALSE))
  expect_identical(r[c(1, 1), ]$id, c(1L, 1L))
})

test_that("rbind() compares levels by their texts, in any encoding", {
  e <- "caf\u00e9"
  l <- iconv(e, "UTF-8", "latin1")
  a <- r8to_raven(data.frame(f = factor(e)))
  b <- r8to_raven(data.frame(f = factor(l)))
  # Two strings of one text: R holds the two encodings as two strings.
  expect_identical(Encoding(levels(b$f)), "latin1")
  expect_identical(levels(rbind(a, b)$f), e)
  expect_identical(as.character(rbind(a, b)$f), c(e, e))
  refuses(rbind(a, r8to_raven(data.frame(f = factor("cafe")))), "bind_column")
})

test_that("rbind() of ordered levels in another order suggests the first value's type", {
  lo_hi <- Raven(
    g = factor(c("lo", "hi"), levels = c("lo", "hi"), ordered = TRUE)
  )
  hi_lo <- Raven(g = factor("lo", levels = c("hi", "lo"), ordered = TRUE))
  e <- refuses(rbind(lo_hi, hi_lo), "bind_column")
  expect_match(conditionMessage(e), "reorder_levels = TRUE", fixed = TRUE)
  first <- list(g = type_factor(levels = c("lo", "hi"), ordered = TRUE))
  a <- r8to_raven(lo_hi, types = first, reorder_levels = TRUE)
  b <- converted(r8to_raven(hi_lo, types = first, reorder_levels = TRUE))
  expect_identical(
    rbind(a, b)$g,
    factor(c("lo", "hi", "lo"), levels = c("lo", "hi"), ordered = TRUE)
  )
  # Ordered levels of another set: no call decides their order.
  mid <- Raven(g = factor("mid", ordered = TRUE))
  e <- refuses(rbind(lo_hi, mid), "bind_column")
  expect_no_match(conditionMessage(e), "Suggestion", fixed = TRUE)
})

test_that("rbind() refuses a unique text or number that two values hold", {
  e <- "caf\u00e9"
  K <- declare_in("tb5", {
    new_table_type(
      "K",
      columns = list(
        s = column(type_character(), unique = TRUE),
        x = column(type_double(), unique = TRUE)
      )
    )
  })
  a <- K(s = c("a", e), x = c(1, 0))
  # One text in two encodings is one value, and `-0` is the number `0`.
  b <- K(s = iconv(e, "UTF-8", "latin1"), x = 2)
  e1 <- refuses(rbind(a, b), "value_problems")
  expect_match(conditionMessage(e1), "`s`: 1 value at row 3", fixed = TRUE)
  e2 <- refuses(rbind(a, K(s = "b", x = -0)), "value_problems")
  expect_match(conditionMessage(e2), "`x`: 1 value at row 3", fixed = TRUE)
  expect_identical(rbind(a, K(s = "b", x = 2))$s, c("a", e, "b"))
})

test_that("r8columns() gives each column's base type, which each() selects", {
  r <- Raven(
    l = c(TRUE, NA),
    i = 1:2,
    d = c(1.5, NA),
    s = c("a", "b"),
    f = factor(c("x", "y")),
    o = factor(c("lo", "hi"), levels = c("lo", "hi"), ordered = TRUE),
    day = as.Date(c("2026-01-01", NA)),
    utc = as.POSIXct(c("2026-01-01 09:00", NA), tz = "UTC"),
    unset = as.POSIXct(c("2026-01-01 09:00", NA), tz = ""),
    civil = r8as_civil(c("2026-01-01 09:00", NA))
  )
  about <- r8columns(r)
  expect_identical(
    about$base_type,
    c(
      "logical",
      "integer",
      "double",
      "character",
      "factor",
      "factor",
      "date",
      "posixct",
      "posixct",
      "civil_datetime"
    )
  )
  # The base type leaves out `allow_missing = TRUE`, the bounds, the levels, and the
  # zone; a declared column takes the base type of its declared type.
  V <- new_table_type(
    "BaseTypes",
    columns = list(
      age = type_double(min = 0, max = 130, allow_missing = TRUE),
      n = type_integer(min = 1L),
      ward = type_factor(c("ED", "ICU")),
      open = type_factor_open(),
      seen = type_posixct(zone = "UTC"),
      any = type_posixct_open()
    ),
    open = TRUE
  )
  v <- V(
    age = c(40, NA),
    n = 1:2,
    ward = factor(c("ED", "ICU")),
    open = factor(c("a", "b")),
    seen = as.POSIXct(c("2026-01-01", "2026-01-02"), tz = "UTC"),
    any = as.POSIXct(c("2026-01-01", "2026-01-02"), tz = "Asia/Tokyo"),
    extra = c("p", "q")
  )
  expect_identical(
    r8columns(v)$base_type,
    c(
      "double",
      "integer",
      "factor",
      "factor",
      "posixct",
      "posixct",
      "character"
    )
  )
  # The declared type of R8::Columns admits the eight base types alone.
  expect_identical(r8validate(about), about)
  expect_error(
    about$base_type <- replace(about$base_type, 1L, "numeric"),
    class = "r8_error"
  )
  # each(base_type = ) selects the columns that r8columns() states.
  for (b in unique(about$base_type)) {
    expect_identical(
      names(r8select(r, each(base_type = b))),
      about$name[about$base_type == b]
    )
  }
})

test_that("the columns of a table have units and descriptions", {
  V <- vitals("tb6")
  v <- r8convert(cases(), V)
  about <- r8columns(v)
  # A value of R8's declared table type, which its type admits.
  expect_s3_class(about, "R8::Columns")
  expect_identical(r8validate(about), about)
  expect_identical(
    names(about),
    c(
      "name",
      "base_type",
      "type",
      "unit",
      "description",
      "of",
      "source_name",
      "sensitive",
      "unique",
      "declared"
    )
  )
  expect_identical(nrow(about), 4L)
  expect_identical(nrow(r8columns(Raven())), 0L)
  expect_identical(about$name, names(v))
  expect_identical(about$unit, c("a", NA, NA, NA))
  expect_identical(about$description, c("Age", NA, NA, NA))
  expect_identical(about$declared, c(TRUE, TRUE, TRUE, FALSE))
  expect_identical(
    r8columns(r8to_raven(iris))$type,
    c(
      rep("double or NA", 4L),
      "factor {\"setosa\", \"versicolor\", \"virginica\"} or NA"
    )
  )
  r <- r8to_raven(v)
  expect_identical(r8columns(r)$unit, c("a", NA, NA, NA))
  expect_identical(r8columns(r[2:1, c("sbp", "age")])$unit, c(NA, "a"))
  r <- r8set(
    r,
    unit = c(sbp = "mmHg"),
    description = c(sbp = "Pressure")
  )
  expect_match(format(r), "mmHg", fixed = TRUE, all = FALSE)
  expect_identical(r8columns(r)$description[1:2], c("Age", "Pressure"))
  r <- r8set(r, unit = c(age = NA), description = c(age = NA, sbp = NA))
  expect_identical(r8columns(r)$unit, c(NA, "mmHg", NA, NA))
  expect_identical(r8columns(r)$description, rep(NA_character_, 4L))
  expect_identical(r8set(r), r)
  # A replaced column and a removed one take their facts along; the others keep
  # theirs.
  r <- r8set(r, unit = c(age = "a"))
  types_changed(r$sbp <- c(1, 2, 3))
  expect_identical(r8columns(r)$unit, c("a", NA, NA, NA))
  expect_message(
    r["age"] <- list(c(0.1, 0.2, 0.3)),
    class = "r8_info_facts_dropped"
  )
  expect_identical(r8columns(r)$unit, rep(NA_character_, 4L))
  # The unit of a declared column is its type's.
  w <- v
  w$age <- w$age + 1
  expect_identical(r8columns(w)$unit[[1L]], "a")
  bad <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  bad(r8set(v, unit = c(age = "mo")), "facts_of_declared")
  bad(r8set(r, unit = c(nope = "a")), "unknown_column")
  bad(r8set(r, unit = c(age = " a")), "unit_blank")
  bad(r8set(r, description = c(age = "")), "description_blank")
  bad(r8set(r, unit = "a"), "not_column_facts")
  bad(r8set(r, unit = list(age = "a")), "not_column_facts")
  bad(r8set(r, unit = c(age = "a", age = "b")), "not_column_facts")
  bad(r8columns(cases()), "not_r8_table")
})

test_that("a column of original texts names its column, which it follows", {
  lab <- Raven(
    id = 1:3,
    crp = c(1.2, NA, NA),
    crp.text = c(NA, "<0.3", "hemolyzed")
  )
  r <- r8set(lab, of = c(crp.text = "crp"))
  expect_identical(r8columns(r)$of, c(NA, NA, "crp"))
  expect_identical(r8columns(lab)$of, rep(NA_character_, 3L))
  # The column it is of keeps it under another name, in rows, sorts, and binds.
  expect_identical(r8columns(r8rename(r, "crp", "crp_mg"))$of[[3L]], "crp_mg")
  expect_identical(
    r8columns(r8rename(r, c("crp", "crp.text"), c("a", "b")))$of,
    c(NA, NA, "a")
  )
  expect_identical(r8columns(r[2:3, ])$of[[3L]], "crp")
  expect_identical(r8columns(r8sort(r, "id"))$of[[3L]], "crp")
  expect_identical(r8columns(r8filter(r, rule(id > 1)))$of[[3L]], "crp")
  expect_identical(r8columns(rbind(r, r))$of[[3L]], "crp")
  expect_identical(r8columns(r8to_raven(r))$of[[3L]], "crp")
  # Without its column, or with its column replaced, it is of none.
  expect_identical(r8columns(r8drop(r, "crp"))$of, c(NA_character_, NA))
  expect_identical(r8columns(r[, c("id", "crp.text")])$of, c(NA_character_, NA))
  s <- r
  types_changed(s$crp <- c(1, 2, 3))
  expect_identical(r8columns(s)$of, rep(NA_character_, 3L))
  expect_identical(
    r8columns(types_changed(r8set(r, list(crp = c(1, 2, 3)))))$of,
    rep(NA_character_, 3L)
  )
  # A document and a saved value carry it; equality and the hash leave it out.
  back <- r8from_json(Raven, r8to_json(r))
  expect_identical(r8columns(back)$of, c(NA, NA, "crp"))
  saved <- unserialize(serialize(r, NULL))
  expect_identical(r8columns(saved)$of, c(NA, NA, "crp"))
  f <- new_function("rows_of", function(t = arg(Raven)) nrow(t))
  expect_match(r8call_to_json(f, r), "\"of\":\"crp\"")
  expect_true(r8equal(r, lab))
  expect_identical(r8hash(r), r8hash(lab))
  # A summary by both columns keeps it; by the texts alone, it is of none.
  both <- r8summarize(r, list(n = calc(n())), by = c("crp", "crp.text"))
  expect_identical(r8columns(both)$of, c(NA, "crp", NA))
  alone <- r8summarize(r, list(n = calc(n())), by = "crp.text")
  expect_identical(r8columns(alone)$of, c(NA_character_, NA))
  expect_identical(
    r8columns(r8set(r, of = c(crp.text = NA)))$of[[3L]],
    NA_character_
  )
  bad <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  bad(r8set(r, of = c(crp.text = "nope")), "column_of")
  bad(r8set(r, of = c(crp.text = "crp.text")), "column_of")
  bad(r8set(r, of = "crp"), "not_column_facts")
  expect_error(rbind(r, lab), class = "r8_error_bind_column")
  # `of` holds on a column of text, and names a column that holds no `of`.
  bad(r8set(r, of = c(id = "crp")), "column_of")
  two <- r8set(r, list(crp.note = c("a", "b", "c")))
  bad(
    r8set(two, of = c(crp.note = "crp.text")),
    "column_of"
  )
})

test_that("a table is a field, an implementor, and an argument", {
  out <- declare_in("tb7", {
    V <- new_table_type("V", columns = list(x = type_double()))
    Size <- new_trait("Size", methods = list(size = trait_method(params(x))))
    size <- Size@size
    impl(Size, target = V, methods = list(size = function(x) nrow(x)))
    impl(Size, target = Raven, methods = list(size = function(x) -nrow(x)))
    total <- generic("total", params(x = arg(V)))
    implement(total, V) <- function(x) sum(x$x)
    Fit <- new_struct(
      "Fit",
      fields = list(
        cases = V,
        more = optional(Raven),
        many = type_vec(Raven),
        any = optional(type_dyn(Size))
      )
    )
    list(V = V, size = size, total = total, Fit = Fit)
  })
  v <- out[["V"]](x = c(1, 2))
  expect_identical(out[["size"]](v), 2L)
  expect_identical(out[["size"]](r8to_raven(iris)), -150L)
  expect_identical(out[["total"]](v), 3)
  expect_error(
    out[["total"]](Raven(x = 1)),
    class = "r8_error_value_problems_argument"
  )
  f <- out[["Fit"]](
    cases = v,
    more = r8to_raven(iris),
    many = list(Raven(a = 1:2), Raven(b = "x")),
    any = v
  )
  expect_identical(f$cases$x, c(1, 2))
  expect_identical(out[["size"]](f$any), 2L)
  expect_identical(r8from_json(out[["Fit"]], r8to_json(f)), f)
  expect_true(r8equal(f, unserialize(serialize(f, NULL))))
  expect_match(r8hash(f), "^sha256:")
  expect_match(
    format(f),
    "cases: <tb7::V> 2 rows \u00d7 1 column",
    fixed = TRUE,
    all = FALSE
  )
  refuses(out[["Fit"]](cases = Raven(x = 1), many = list()), "value_problems")
  refuses(
    out[["Fit"]](cases = data.frame(x = 1), many = list()),
    "value_problems"
  )
})

test_that("equality and the hash cover the order and the units, not descriptions", {
  r <- Raven(a = c(1, NA), b = c("x", "y"))
  differs <- list(
    Raven(b = c("x", "y"), a = c(1, NA)),
    r8to_raven(
      data.frame(a = c(1, NaN), b = c("x", "y")),
      types = list(a = type_double(allow_missing = TRUE))
    ),
    Raven(a = c(1L, NA), b = c("x", "y")),
    r8set(r, unit = c(a = "kg"))
  )
  for (x in differs) {
    expect_false(r8equal(r, x))
    expect_false(identical(r8hash(r), r8hash(x)))
  }
  d <- r8set(r, description = c(a = "Weight"))
  expect_true(r8equal(r, d))
  expect_identical(r8hash(r), r8hash(d))
  expect_false(identical(r, d) && identical(r8columns(r), r8columns(d)))
  for (x in c(list(r, d), differs)) {
    back <- r8from_json(Raven, r8to_json(x))
    expect_identical(back, x)
    expect_identical(r8columns(back), r8columns(x))
    expect_identical(r8columns(unserialize(serialize(x, NULL))), r8columns(x))
  }
})

test_that("a table reads as a data frame in R's own functions", {
  r <- r8to_raven(iris)
  fit <- stats::lm(Sepal.Length ~ Petal.Length, data = iris)
  expect_equal(
    stats::coef(stats::lm(Sepal.Length ~ Petal.Length, data = r)),
    stats::coef(fit)
  )
  expect_identical(
    dim(stats::model.matrix(Sepal.Length ~ Species, data = r)),
    c(150L, 3L)
  )
  expect_identical(
    stats::aggregate(Sepal.Length ~ Species, data = r, FUN = mean),
    stats::aggregate(Sepal.Length ~ Species, data = iris, FUN = mean)
  )
  expect_identical(with(r, mean(Sepal.Width)), mean(iris$Sepal.Width))
  expect_identical(as.data.frame(r), iris)
  skip_if_not_installed("data.table")
  expect_identical(
    as.data.frame(data.table::as.data.table(r)),
    iris
  )
})

test_that("R's functions of data frames read a table or name R8's", {
  x <- Raven(
    a = c(1, 1, 2, NA),
    b = c(2, 2, 7, 1),
    g = c("u", "u", "v", "v")
  )
  d <- as.data.frame(x)
  n <- r8select(x, c("a", "b"))
  m <- as.data.frame(n)
  for (f in list(as.matrix, t, is.na, summary, dim)) {
    expect_identical(f(n), f(m))
  }
  expect_identical(apply(n, 1, sum), apply(m, 1, sum))
  expect_identical(scale(n), scale(m))
  expect_identical(duplicated(x), duplicated(d))
  expect_identical(anyDuplicated(x), anyDuplicated(d))
  expect_identical(stats::model.frame(n), stats::model.frame(m))
  expect_identical(unique(x), x[c(1, 3, 4), ])
  expect_identical(stats::na.omit(x), x[1:3, ])
  expect_identical(nrow(stats::na.omit(Raven(a = c(NA, NA_real_)))), 0L)
  parts <- split(x, x$g)
  expect_identical(parts, list(u = x[1:2, ], v = x[3:4, ]))
  expect_identical(split(x, ~g), parts)
  for (f in list(
    function() cbind(x, x),
    function() cbind(1, x),
    function() transform(x, z = a),
    function() within(x, z <- a)
  )) {
    expect_error(f(), "r8set(x, ", fixed = TRUE, class = "r8_operation_error")
  }
  expect_error(
    subset(x, a > 1),
    class = "r8_error_subset_of_table"
  )
  for (f in list(sort, order)) {
    expect_error(f(x), class = "r8_error_sort_of_table")
  }
  for (z in list(c(0, -0, 1), c(-0, 0, -1), c(0, -0))) {
    v <- Raven(z = z)$z
    expect_identical(1 / min(v), 1 / min(z))
    expect_identical(1 / max(v), 1 / max(z))
  }
})


test_that("a table has at most as many rows as R counts", {
  refuses <- function(expr) {
    expect_error(expr, "at most 2,147,483,647 rows", class = "r8_value_error")
  }
  refuses(Raven(a = seq_len(2^31)))
  x <- Raven(a = seq_len(2^30))
  refuses(rbind(x, x))
})


test_that("data.table changes no table that it is given or that it is read from", {
  skip_if_not_installed("data.table")
  n <- 1000L
  first <- function(r) .subset2(r, "a")[[1L]]
  make <- function() data.frame(a = runif(n), b = runif(n))
  dt <- data.table::as.data.table(make())
  r <- r8to_raven(dt)
  data.table::set(dt, 1L, "a", -1)
  data.table::setnames(dt, "a", "q")
  expect_true(first(r) >= 0)
  expect_identical(names(r), c("a", "b"))
  r <- r8to_raven(make())
  expect_error(data.table::set(r, 1L, "a", -1))
  expect_error(data.table::setnames(r, "a", "q"))
  x <- as.data.frame(r)
  data.table::setDT(x)
  data.table::set(x, 1L, "a", -1)
  x <- data.table::as.data.table(r)
  data.table::set(x, 1L, "a", -1)
  x <- data.table::data.table(a = r$a)
  data.table::set(x, 1L, "a", -1)
  expect_true(first(r) >= 0)
  expect_identical(r8validate(r), r)
  # setDT() of the value itself takes its type, and the value says so.
  x <- r
  data.table::setDT(x)
  expect_error(r8validate(r), class = "r8_error_not_value")
})

test_that("no operation on a table copies a column that it does not change", {
  skip_on_cran()
  n <- 1e6
  d <- as.data.frame(lapply(1:8, function(i) runif(n)))
  names(d) <- letters[1:8]
  few <- 2^18
  memory <- function(expr) {
    expr <- substitute(expr)
    env <- parent.frame()
    before <- gc(reset = TRUE)["Vcells", "used"]
    x <- eval(expr, env)
    8 * (gc()["Vcells", "max used"] - before)
  }
  r <- r8to_raven(d)
  expect_lt(memory(r8to_raven(d)), few)
  expect_lt(memory(r[, -1]), few)
  expect_lt(memory(r[, c("b", "c")]), few)
  expect_lt(memory(as.data.frame(r)), few)
  expect_lt(memory(r$a), few)
  expect_lt(
    memory({
      u <- r
      u$a <- d$b
      u <- r8set(u, list(new = d$c))
      u <- r8drop(u, "b")
    }),
    few
  )
  expect_lt(memory(r8validate(r)), few)
  expect_lt(memory(r8to_raven(r)), few)
  # The rows of a table are new columns.
  expect_lt(memory(r[1:10, ]), few)
})

test_that("a table's print writes its shape with U+00D7 and its column names in bold", {
  r <- r8to_raven(data.frame(a = 1:2, b = c("x", "y")))
  expect_identical(
    unclass(format(r))[[1L]],
    "<raven table> 2 rows \u00d7 2 columns"
  )
  ansi <- unclass(with_env(c(COLORTERM = ""), format(r, output_type = "ansi")))
  expect_match(ansi[[3L]], "\033[1m      a\033[0m", fixed = TRUE)
  expect_match(ansi[[3L]], "\033[1mb        \033[0m", fixed = TRUE)
  # One column a line: the role of a column's name in `r8inspect()`.
  spans <- attr(r8inspect(r), "r8_spans")
  expect_identical(spans$role[spans$line == 2L][[1L]], "column_name")
  # Output in ASCII alone writes `x`.
  local_mocked_bindings(shows_unicode = function() FALSE)
  expect_identical(unclass(format(r))[[1L]], "<raven table> 2 rows x 2 columns")
})

test_that("a table prints as a grid that says what it leaves out", {
  withr_width <- options(width = 80L, r8.table_style = "grid")
  on.exit(options(withr_width))
  # A session that does not write UTF-8 has an ASCII sign.
  lines <- function(x) sub("\u00d7", "x", unclass(format(x)), fixed = TRUE)
  out <- lines(r8to_raven(iris))
  # A factor's count of levels is on the line of units.
  expect_identical(
    out[c(1:5, 10L, 11L)],
    c(
      "<raven table> 150 rows x 5 columns",
      "     Sepal.Length  Sepal.Width  Petal.Length  Petal.Width  Species",
      "           double       double        double       double  factor",
      "                                                           3 levels",
      "  1           5.1          3.5           1.4          0.2  setosa",
      "     ... 140 rows not shown",
      "146           6.7          3.0           5.2          2.3  virginica"
    )
  )
  r <- r8set(
    Raven(
      a = c(1.25, NA, 100),
      b = c("x", NA, "long text that is cut somewhere")
    ),
    unit = c(a = "kg")
  )
  expect_identical(
    lines(r),
    c(
      "<raven table> 3 rows x 2 columns",
      "        a  b",
      "   double  character",
      "       kg",
      "     1 NA  1 NA",
      "1    1.25  x",
      "2      NA  <NA>",
      "3  100.00  long text that is cut somewhere"
    )
  )
  wide <- r8to_raven(as.data.frame(matrix(0, 2L, 40L)))
  expect_match(lines(wide), "^[0-9]+ columns not shown: V", all = FALSE)
  expect_true(all(nchar(lines(wide)) <= 80L))
  expect_match(
    lines(Raven(x = numeric(3e5))),
    "missing cells are not counted in 300,000 cells",
    all = FALSE
  )
  expect_identical(lines(Raven()), "<raven table> 0 rows x 0 columns")
  V <- vitals("grid")
  expect_match(
    lines(r8convert(cases(), V))[[1L]],
    "<grid::Vitals table> 3 rows x 4 columns"
  )
  hidden <- declare_in("grid", {
    new_table_type(
      "H",
      columns = list(x = field(type_integer(), sensitive = TRUE))
    )
  })
  expect_false(any(grepl("42", lines(hidden(x = 42L)))))
  # ggplot2 takes a dim() of plain integers.
  expect_identical(dim(wide), c(2L, 40L))
})

test_that("many sets of columns leave nothing behind", {
  skip_on_cran()
  w <- as.data.frame(matrix(0, 2L, 2000L))
  r <- r8to_raven(w)
  set.seed(1)
  for (i in 1:20) {
    r[, sort(sample(2000L, 1000L))]
  }
  before <- sum(gc()[, 2L])
  for (i in 1:100) {
    r[, sort(sample(2000L, 1000L))]
  }
  expect_lt(sum(gc()[, 2L]) - before, 1)
})

test_that("a table is valid after any operations, as a full check finds", {
  V <- vitals("tb8")
  set.seed(7)
  v <- r8convert(cases(20L), V)
  for (k in 1:150) {
    n <- nrow(v)
    v <- switch(
      sample(6L, 1L),
      v[sample(n, sample(3:20, 1L), replace = TRUE), ],
      {
        v$age <- runif(n, 0, 129)
        v
      },
      {
        # A column of another type replaces an extra column after r8drop().
        name <- paste0("x", sample(3L, 1L))
        if (name %in% names(v)) {
          v <- r8drop(v, name)
        }
        r8set(
          v,
          stats::setNames(
            sample(
              list(
                runif(n),
                sample.int(9L, n, TRUE),
                sample(c("u", NA), n, TRUE),
                factor(sample(c("p", "q"), n, TRUE)),
                rep(NA_real_, n)
              ),
              1L
            ),
            name
          )
        )
      },
      v[, unique(c("sbp", "age", "grp", sample(names(v), 2L)))],
      if (n < 60L) rbind(v, v[sample(n, 2L), ]) else v[1:5, ],
      {
        extra <- setdiff(names(v), c("age", "sbp", "grp"))
        if (length(extra) > 0L) r8drop(v, extra[[1L]]) else v
      }
    )
    expect_s3_class(v, "tb8::Vitals")
    r8validate(v)
    plain <- as.data.frame(v)
    expect_identical(as.data.frame(r8convert(plain, V)), plain)
    expect_true(r8equal(v, r8convert(plain, V)))
    expect_identical(r8hash(v), r8hash(r8convert(plain, V)))
  }
})

test_that("a table of another declaration is refused and updated", {
  V <- vitals("tb9")
  v <- r8convert(cases(), V)
  V2 <- declare_in("tb9", {
    new_table_type(
      "Vitals",
      columns = list(
        sbp = type_double(min = 0, max = 400),
        age = column(type_double(min = 0), unit = "a"),
        grp = type_factor(c("a", "b"), allow_missing = TRUE)
      ),
      open = TRUE,
      rules = list(rule(age < 130, id = "OLD"))
    )
  })
  expect_identical(v$age, c(31, 32, 33))
  refuses(v[1, ], "declaration_changed")
  refuses(v$age <- c(1, 2, 3), "value_problems")
  u <- r8update(v)
  expect_identical(names(u), c("sbp", "age", "grp", "sex"))
  expect_identical(u[1, ]$sex, "f")
  declare_in("tb9", {
    new_table_type(
      "Vitals",
      columns = list(age = column(type_double(), unit = "mo"))
    )
  })
  expect_error(r8update(u), class = "r8_error_update_refused")
})

test_that("a saved table reads in a session that did not declare it", {
  V <- vitals("tb10")
  r <- r8set(r8to_raven(iris), unit = c(Sepal.Length = "cm"))
  v <- r8convert(cases(), V)
  path <- tempfile(fileext = ".rds")
  saveRDS(list(r, v), path)
  back <- readRDS(path)
  expect_identical(back, list(r, v))
  expect_identical(r8columns(back[[1L]]), r8columns(r))
  # The facts are in the record of the table's metadata, whose checksum
  # refuses a damaged byte.
  bytes <- serialize(r, NULL, xdr = FALSE)
  magic <- c(charToRaw("R8M"), as.raw(0L))
  starts <- which(vapply(
    seq_len(length(bytes) - 3L),
    function(i) identical(bytes[i + 0:3], magic),
    NA
  ))
  expect_length(starts, 1L)
  at <- which(vapply(
    seq_len(length(bytes) - 1L),
    function(i) identical(bytes[i + 0:1], charToRaw("cm")),
    NA
  ))
  bytes[at[at > starts][[1L]] + 1L] <- charToRaw("x")
  e <- expect_error(
    unserialize(bytes),
    "the record of its table's metadata does not decode"
  )
  expect_identical(e$code, "object_altered")
})

test_that("an index is R's, and a rule chooses rows", {
  r <- r8to_raven(iris)
  d <- iris
  same <- function(x, y) {
    row.names(y) <- NULL
    expect_identical(as.data.frame(x), y)
  }
  wide <- rule(Petal.Width > mean(Petal.Width))
  same(
    r[wide, c("Species", "Petal.Width")],
    d[d$Petal.Width > mean(d$Petal.Width), c("Species", "Petal.Width")]
  )
  same(r[rule(Petal.Width > 2), ], d[d$Petal.Width > 2, ])
  same(
    r[rule(Petal.Width > 2), "Species"],
    d[d$Petal.Width > 2, "Species", drop = FALSE]
  )
  same(r[!wide, 1:2], d[d$Petal.Width <= mean(d$Petal.Width), 1:2])
  # Base's forms, positions, and R's variables.
  idx <- c(5L, 2L)
  cols <- c("Species", "Sepal.Width")
  same(r[idx, cols], d[idx, cols])
  same(r[order(-r$Sepal.Length), ], d[order(-d$Sepal.Length), ])
  same(r[which(r$Petal.Width > 2), ], d[which(d$Petal.Width > 2), ])
  same(r[names(r) != "Species"], d[names(d) != "Species"])
  same(r[sapply(r, is.numeric)], d[sapply(d, is.numeric)])
  same(
    r[r$Petal.Width > 2, "Species"],
    d[d$Petal.Width > 2, "Species", drop = FALSE]
  )
  f <- function(tab, rows, columns) tab[rows, columns]
  same(f(r, 1:3, 2), d[1:3, 2, drop = FALSE])
  same(
    f(r, wide, "Species"),
    d[d$Petal.Width > mean(d$Petal.Width), "Species", drop = FALSE]
  )
})

test_that("what a call means does not depend on the table or on the session", {
  r <- Raven(age = c(1, 50), x = 1:2)
  # R's variable, though the table has a column of its name.
  age <- c(TRUE, FALSE)
  expect_identical(r[age, ]$x, 1L)
  f <- function(tab, x) tab[, x]
  expect_identical(names(f(r, "age")), "age")
  # A column, though R has a variable of its name.
  expect_identical(r[rule(age > 40), ]$x, 2L)
  g <- function(tab, age) tab[rule(age > val(age)), ]
  expect_identical(g(r, 40)$x, 2L)
  # The same line after the table has a column of a variable's name.
  keep <- 2L
  before <- as.data.frame(r[keep, "x"])
  r <- r8set(r, list(keep = c(1L, 1L)))
  expect_identical(as.data.frame(r[keep, "x"]), before)
})

test_that("an index that asks for no row says so", {
  x <- Raven(a = 1:3)
  refuses <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  refuses(x[list(1), ], "not_row_index")
  refuses(x[2^60, ], "index_out_of_range")
  refuses(x[1e300, ], "index_out_of_range")
  refuses(x[Inf, ], "index_not_whole")
  refuses(x[1.5, ], "index_not_whole")
  refuses(x[, NA], "index_na")
  d <- data.frame(a = 1, b = 2)
  names(d)[[2L]] <- NA
  refuses(r8to_raven(d), "value_problems")
})


test_that("NULL is the empty index, as integer(0) is, as in a data frame", {
  d <- data.frame(a = 1:3, b = c(1.5, 2.5, 3.5))
  x <- r8to_raven(d)
  k <- NULL
  shape <- function(y) list(dim(y), names(y))
  # Reads: no column or no row, as base R gives them.
  expect_identical(shape(x[NULL]), shape(d[NULL]))
  expect_identical(shape(x[k]), shape(d[k]))
  expect_identical(shape(x[NULL, ]), shape(d[NULL, ]))
  expect_identical(shape(x[, NULL]), shape(d[, NULL]))
  expect_identical(shape(x[NULL, NULL]), shape(d[NULL, NULL]))
  expect_identical(shape(x[1, NULL]), shape(d[1, NULL]))
  expect_identical(shape(x[k, "a"]), list(c(0L, 1L), "a"))
  expect_identical(shape(x[integer(0)]), shape(d[integer(0)]))
  expect_identical(shape(x[integer(0), ]), shape(d[integer(0), ]))
  # Writes: no cell, as base R writes none.
  writes <- function(y) {
    p <- y
    p[NULL, "a"] <- 9L
    q <- y
    q[k, "a"] <- 9L
    r <- y
    r[1, NULL] <- 9L
    s <- y
    s[integer(0), "a"] <- 9L
    list(p$a, q$a, r$a, s$a)
  }
  expect_identical(writes(x), writes(d))
  expect_identical(writes(x), rep(list(1:3), 4L))
})


test_that("a slip in an index is an error that gives the form", {
  r <- r8to_raven(iris)
  refuses(
    r[Petal.Width > 2, ],
    "column_name_unquoted"
  )
  refuses(r[Species], "column_name_unquoted")
  refuses(
    r[, c(Species, Petal.Width)],
    "column_name_unquoted"
  )
  wide <- rule(Petal.Width > 2)
  refuses(r[wide], "rule_after_comma")
  m <- Raven(a = c(1, NA, 3), flag = c(TRUE, NA, FALSE))
  refuses(
    m[m$a > 1, ],
    "condition_missing"
  )
  expect_identical(m[which(m$a > 1), ]$a, 3)
  # Another error of the index is R's own.
  expect_error(r[stop("mine"), ], "mine")
  expect_error(r[nothing_here > 1, ], "nothing_here")
})

test_that("an error inside the index of a read names the method's call", {
  r <- r8to_raven(iris)
  call_of <- function(expr) {
    deparse(conditionCall(tryCatch(expr, error = identity)))
  }
  expect_identical(call_of(r[stop("p")]), '`[.r8_table`(r, stop("p"))')
  expect_identical(call_of(r[stop("p"), ]), '`[.r8_table`(r, stop("p"), )')
  expect_identical(call_of(r[, stop("p")]), '`[.r8_table`(r, , stop("p"))')
  expect_identical(
    call_of(r[stop("p"), "Species"]),
    '`[.r8_table`(r, stop("p"), "Species")'
  )
  f <- function() stop("inner")
  expect_identical(call_of(r[f()]), "f()")
  expect_identical(call_of(r[1 + "a"]), '1 + "a"')
  refuses(r[1, , drop = TRUE], "drop_of_table")
  fake <- structure(list(a = 1), class = c("a::B", "r8_table", "r8_value"))
  refuses(fake[1], "value_without_identity")
  refuses(fake[1, drop = TRUE], "value_without_identity")
  refuses(r[rule(Petal.Width > 2)], "rule_after_comma")
})

test_that("the refusal of a column read as a variable receives the expression", {
  r <- r8to_raven(iris)
  received <- function(expr) {
    e <- tryCatch(expr, r8_error_column_name_unquoted = identity)
    sub(".*Received: *([^\n]*).*", "\\1", conditionMessage(e))
  }
  expect_identical(
    received(r[Petal.Width > 2, ]),
    "the expression Petal.Width > 2"
  )
  expect_identical(received(r[Species]), "the expression Species")
  expect_identical(received(r8select(r, Species)), "the expression Species")
  expect_identical(
    received(r8select(r, c(Species, Petal.Width))),
    "the expression c(Species, Petal.Width)"
  )
  e <- tryCatch(r[Species], r8_error = identity)
  expect_identical(r8diagnostic(e)$received$kind, "expression")
})

test_that("an index names a column as a variable at any width, and another error is R's", {
  w <- r8to_raven(stats::setNames(rep(list(1:2), 300L), paste0("v", 1:300)))
  # An unbound name that is a column is R8's refusal, in an index and in a
  # typed parameter; an unbound name that is no column is R's error.
  refuses(w[v300], "column_name_unquoted")
  refuses(w[, c(v1, v300)], "column_name_unquoted")
  refuses(r8select(w, v300), "column_name_unquoted")
  not_r8 <- function(expr) {
    e <- tryCatch(expr, error = identity)
    inherits(e, "error") && !inherits(e, "r8_error")
  }
  expect_true(not_r8(w[nothing_here]))
  expect_true(not_r8(r8select(w, nothing_here)))
  # A name that is a column and a variable reads the variable.
  v300 <- 2L
  expect_identical(names(w[v300]), "v2")
  v300 <- "v2"
  expect_message(
    s <- r8select(w, v300),
    class = "r8_info_column_name_from_variable"
  )
  expect_identical(names(s), "v2")
  # An argument passed on reads its value, and an unbound one is R's error.
  g <- function(k) w[k, ]
  expect_identical(nrow(g(1L)), 1L)
  expect_true(not_r8(g(nothing_here)))
  # An index that is a parameter with no value but its default is missing, as
  # in a data frame.
  f <- function(x, i = i) x[i, ]
  d <- data.frame(a = 1:2, b = 3:4)
  expect_identical(dim(f(r8to_raven(d))), dim(f(d)))
  # An error of another source, where every name of the index is bound, is R's.
  f <- function(...) stop("elsewhere")
  k <- 1L
  v1 <- 2L
  expect_true(not_r8(w[f(k, v1), ]))
  expect_error(w[f(k, v1), ], "elsewhere")
  # An index that fails elsewhere and holds an unbound name of a column names
  # that column.
  r <- r8to_raven(iris)
  e <- tryCatch(r[c(stop("e"), Species), ], error = identity)
  expect_s3_class(e, "r8_error_column_name_unquoted")
  expect_identical(
    conditionMessage(e),
    paste0(
      "The index reads `Species` as a variable, and it is a column of the table. [column_name_unquoted]\n",
      "    Expected: a rule for a condition on columns, rule(c(stop(\"e\"), Species))\n",
      "    Received: the expression c(stop(\"e\"), Species)"
    )
  )
})

test_that("a table prints in a box, a missing text as <NA>, by display widths", {
  op <- options(width = 80L, r8.table_style = NULL)
  on.exit(options(op))
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "the box needs UTF-8")
  r <- r8set(
    Raven(
      a = c(1.25, NA, 100),
      b = c("x", NA, "long text that is cut somewhere")
    ),
    unit = c(a = "kg")
  )
  expect_identical(
    unclass(format(r))[-1L],
    c(
      "\u250c\u2500\u2500\u2500\u252c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u252c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2510",
      "\u2502   \u2502      a \u2502 b                               \u2502",
      "\u2502   \u2502 double \u2502 character                       \u2502",
      "\u2502   \u2502     kg \u2502                                 \u2502",
      "\u2502   \u2502   1 NA \u2502 1 NA                            \u2502",
      "\u251c\u2500\u2500\u2500\u253c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u253c\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2524",
      "\u2502 1 \u2502   1.25 \u2502 x                               \u2502",
      "\u2502 2 \u2502     NA \u2502 <NA>                            \u2502",
      "\u2502 3 \u2502 100.00 \u2502 long text that is cut somewhere \u2502",
      "\u2514\u2500\u2500\u2500\u2534\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2534\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2518"
    )
  )
  # A wide character takes two columns, and the lines stay aligned.
  w <- unclass(format(Raven(name = c("\u6771\u4eac", "x"))))
  expect_identical(length(unique(nchar(w[-1L], type = "width"))), 1L)
  expect_error(print(r, table_style = "fancy"), "\"box\" or \"grid\"")
})

test_that("a header states each date-time's zone and each factor's levels", {
  op <- options(width = 120L, r8.table_style = "grid")
  on.exit(options(op))
  lines <- function(x) sub("\u00d7", "x", unclass(format(x)), fixed = TRUE)
  # A stated zone gives each cell its offset, across a change of daylight
  # saving time; an unset zone gives the UTC reading with Z.
  z <- Raven(
    stated = .POSIXct(c(1774745999, 1774746000), tz = "Europe/Paris"),
    utc = .POSIXct(c(0, 1.5), tz = "UTC"),
    unset = .POSIXct(c(0, 86400), tz = ""),
    grade = factor(
      c("low", "high"),
      levels = c("low", "mid", "high"),
      ordered = TRUE
    ),
    one = factor(c("a", "a"))
  )
  expect_identical(
    lines(z)[-1L],
    c(
      "   stated                      utc                           unset                 grade     one",
      "   POSIXct                     POSIXct                       POSIXct               ordered   factor",
      "   Europe/Paris                UTC                           zone unset            3 levels  1 level",
      "1  2026-03-29 01:59:59 +01:00  1970-01-01 00:00:00 +00:00    1970-01-01 00:00:00Z  low       a",
      "2  2026-03-29 03:00:00 +02:00  1970-01-01 00:00:01.5 +00:00  1970-01-02 00:00:00Z  high      a"
    )
  )
  # An open column reads its cells in the zone of its vector.
  o <- r8to_raven(
    data.frame(
      when = .POSIXct(c(0, 1), tz = "Asia/Tokyo"),
      f = factor(c("u", "v"))
    ),
    types = list(when = type_posixct_open(), f = type_factor_open())
  )
  expect_identical(
    lines(o)[-1L],
    c(
      "   when                        f",
      "   POSIXct                     factor",
      "   any zone                    open",
      "1  1970-01-01 09:00:00 +09:00  u",
      "2  1970-01-01 09:00:01 +09:00  v"
    )
  )
  # The print reads the same whatever the session's zone.
  tz <- Sys.getenv("TZ", unset = NA)
  on.exit(
    if (is.na(tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = tz),
    add = TRUE
  )
  Sys.setenv(TZ = "America/New_York")
  in_new_york <- lines(z)
  Sys.setenv(TZ = "Asia/Kolkata")
  expect_identical(lines(z), in_new_york)
  # A unit has no brackets on a row of its own.
  w <- r8set(
    Raven(w = c(60.5, 72), at = .POSIXct(c(0, 1), tz = "UTC")),
    unit = c(w = "kg")
  )
  expect_identical(lines(w)[3:4], c("   double  POSIXct", "       kg  UTC"))
})

test_that("a raven's own rules print below it, three at most", {
  op <- options(width = 80L, r8.table_style = "grid")
  on.exit(options(op))
  lines <- function(x) {
    gsub(
      "\u2026",
      "...",
      sub("\u00d7", "x", unclass(format(x)), fixed = TRUE),
      fixed = TRUE
    )
  }
  bp <- r8to_raven(
    data.frame(sbp = c(120, 135), dbp = c(80, 85)),
    rules = list(
      PRESSURES = rule(dbp < sbp),
      rule(sbp < 300),
      rule(dbp > 0, when = !is.na(dbp)),
      rule(dbp < 200),
      rule(sbp > 20)
    )
  )
  expect_identical(
    lines(bp)[-(1:5)],
    c(
      "rule PRESSURES: dbp < sbp",
      "rule: sbp < 300",
      "rule: dbp > 0, when !is.na(dbp)",
      "... 2 more rules"
    )
  )
  expect_identical(
    lines(r8to_raven(bp, rules = list(rule(sbp < 300))))[-(1:5)],
    "rule: sbp < 300"
  )
  # The rules of a named type belong to its type and are not repeated.
  V <- vitals("rules_print")
  expect_false(any(grepl("^rule", lines(r8convert(cases(), V)))))
  expect_identical(
    grep("^rule", lines(r8to_raven(r8convert(cases(), V))), value = TRUE),
    "rule OLD: age < 130"
  )
})

test_that("a box wider than the width cuts its widest texts first, then drops columns", {
  op <- options(r8.table_style = NULL)
  on.exit(options(op))
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "the box needs UTF-8")
  t <- Raven(
    id = 1:2,
    note = c("a note of some length that goes on", "b"),
    label = c("a fairly long label", "x"),
    n = c(1.5, 2)
  )
  row_1 <- function(width) {
    options(width = width)
    unclass(format(t))[[6L]]
  }
  # The widest text gives way first; the narrower keeps its width.
  expect_identical(
    row_1(80L),
    "\u2502 1 \u2502       1 \u2502 a note of some length that goe\u2026 \u2502 a fairly long label \u2502    1.5 \u2502"
  )
  # Both give way, to one width; the number is never cut.
  expect_identical(
    row_1(60L),
    "\u2502 1 \u2502       1 \u2502 a note of some\u2026 \u2502 a fairly long \u2026 \u2502    1.5 \u2502"
  )
  # At their floors, columns drop from the right, and the line below names them.
  options(width = 30L)
  out <- unclass(format(t))
  expect_identical(
    out[[6L]],
    "\u2502 1 \u2502       1 \u2502 a note of s\u2026 \u2502"
  )
  expect_identical(out[[9L]], "2 columns not shown: label, n")
  expect_true(all(nchar(out[-1L], type = "width") <= 30L))
  # A cut keeps whole characters, by display width.
  w <- unclass(format(Raven(
    name = c(
      "\u65e5\u672c\u8a9e\u306e\u30c6\u30ad\u30b9\u30c8\u3067\u3059\u3001\u3068\u3066\u3082\u9577\u3044",
      "x"
    ),
    n = 1:2
  )))
  expect_identical(
    w[[6L]],
    "\u2502 1 \u2502 \u65e5\u672c\u8a9e\u306e\u30c6\u2026  \u2502       1 \u2502"
  )
  expect_identical(length(unique(nchar(w[-1L], type = "width"))), 1L)
})

scenario(
  "F26",
  "a table's print states the zone of its date-times and the rules it checks",
  situation = "A user reads the admissions of a clinic in Tokyo into a raven with the rule that discharge follows admission, prints it to check the times before an analysis, and copies a time from the print into a report.",
  risk = "The print shows clock readings without their zone, so a reader takes a time in Tokyo for one in UTC, nine hours off; or it leaves out the rules, so the user does not know which relations a later write is checked against.",
  result = "The header names the zone, Asia/Tokyo, and each cell carries its offset, +09:00, so a copied time is one instant. The rule prints below the table with its ID, and r8rules() gives it, as a list that r8to_raven(x, rules = ) takes.",
  code = {
    op <- options(width = 80L, r8.table_style = "grid")
    on.exit(options(op))
    stays <- r8to_raven(
      data.frame(
        admitted = .POSIXct(c(1767225600, 1767312000), tz = "Asia/Tokyo"),
        discharged = .POSIXct(c(1767398400, 1767484800), tz = "Asia/Tokyo")
      ),
      rules = list(ORDER = rule(admitted <= discharged))
    )
    out <- unclass(format(stays))
    expect_identical(
      out[4:5],
      c(
        "   Asia/Tokyo                  Asia/Tokyo",
        "1  2026-01-01 09:00:00 +09:00  2026-01-03 09:00:00 +09:00"
      )
    )
    expect_identical(out[[7L]], "rule ORDER: admitted <= discharged")
    expect_identical(names(r8rules(stays)), "ORDER")
    expect_identical(
      r8rules(r8to_raven(stays, rules = r8rules(stays))),
      r8rules(stays)
    )
  }
)

test_that("a table of no rows prints its header in a closed box", {
  op <- options(width = 80L, r8.table_style = NULL)
  on.exit(options(op))
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "the box needs UTF-8")
  line_of <- function(left, mid, right, widths) {
    paste0(left, paste(strrep("\u2500", widths + 2L), collapse = mid), right)
  }
  none <- r8filter(Raven(a = c(1.5, 2), b = c("x", "y")), rule(a > 10))
  expect_identical(
    unclass(format(none))[-1L],
    c(
      line_of("\u250c", "\u252c", "\u2510", c(6L, 9L)),
      "\u2502      a \u2502 b         \u2502",
      "\u2502 double \u2502 character \u2502",
      line_of("\u2514", "\u2534", "\u2518", c(6L, 9L))
    )
  )
  # One column, the narrowest box.
  expect_identical(
    unclass(format(none[, "a"]))[-1L],
    c(
      line_of("\u250c", "", "\u2510", 6L),
      "\u2502      a \u2502",
      "\u2502 double \u2502",
      line_of("\u2514", "", "\u2518", 6L)
    )
  )
  # The grid has no margin of row numbers.
  options(r8.table_style = "grid")
  expect_identical(
    unclass(format(none))[-1L],
    c("       a  b", "  double  character")
  )
})

test_that("a table of no columns keeps its rows", {
  d <- data.frame(a = 1:3)
  x <- r8to_raven(d)
  none <- c(3L, 0L)
  expect_identical(dim(r8to_raven(d[, 0L, drop = FALSE])), none)
  expect_identical(dim(r8select(x, character())), none)
  expect_identical(dim(x[2:3, character()]), c(2L, 0L))
  y <- r8drop(x, "a")
  expect_identical(dim(y), none)
  expect_identical(dim(as.data.frame(y)), none)
  expect_identical(dim(r8to_raven(y)), none)
  expect_identical(dim(rbind(y, y)), c(6L, 0L))
  expect_match(format(y)[[1L]], "3 rows", fixed = TRUE)
  # The first column it takes has a cell per row.
  expect_error(r8set(y, list(b = 1:5)), class = "r8_error_value_problems")
  z <- r8set(y, list(b = c("p", "q", "r")))
  expect_identical(dim(z), c(3L, 1L))
  expect_null(attr(z, "row.names"))
  # Documents, saved values, equality, and the hash keep the rows.
  doc <- r8to_json(y)
  expect_match(doc, "\"$length\":3", fixed = TRUE)
  expect_true(r8equal(r8from_json(R8::Raven, doc), y))
  expect_true(r8equal(unserialize(serialize(y, NULL)), y))
  empty <- r8to_raven(data.frame())
  expect_identical(dim(empty), c(0L, 0L))
  expect_false(r8equal(y, empty))
  expect_false(identical(r8hash(y), r8hash(empty)))
  # A table of no rows has no row names.
  expect_identical(dim(r8select(x[integer(0), ], character())), c(0L, 0L))
  expect_identical(r8drop(x, character()), x)
})

test_that("a table type made from the schema of a raven keeps its sensitive columns", {
  d <- data.frame(id = c(1, 2), crp = c(700.5, 800.5))
  x <- r8set(r8to_raven(d), sensitive = c(crp = TRUE))
  s <- r8schema(x)
  declare_in("schemasensitive", {
    Labs <- new_table_type("Labs", like = s)
    y <- r8convert(x, Labs)
    expect_identical(r8columns(y)$sensitive, c(FALSE, TRUE))
    expect_error(y$crp, class = "r8_error_column_sensitive")
    shown <- format(y)
    expect_true(any(grepl("<sensitive>", shown, fixed = TRUE)))
    expect_false(any(grepl("700|800", shown)))
    expect_match(format(Labs)[[3L]], "^  crp: double .*, sensitive$")
    # The type states the mark for a table that has none.
    expect_identical(r8columns(r8convert(d, Labs))$sensitive, c(FALSE, TRUE))
    # Its raven has the mark, and so has the schema of either.
    expect_identical(r8columns(r8to_raven(y))$sensitive, c(FALSE, TRUE))
    expect_identical(r8schema(y), s)
  })
  # A schema of the table without the mark declares a column without it.
  plain <- r8schema(r8set(x, sensitive = c(crp = FALSE)))
  expect_identical(plain, r8schema(r8to_raven(d)))
})

test_that("r8schema() of a table gives its columns, which declare a table type", {
  d <- iris[c(1L, 51L), ]
  rownames(d) <- NULL
  x <- r8set(
    r8to_raven(d),
    unit = c(Sepal.Length = "cm"),
    description = c(Species = "The species.")
  )
  s <- r8schema(x)
  expect_s3_class(s, "r8_field_type")
  cols <- unclass(s)[["columns"]]
  expect_identical(vapply(cols, `[[`, "", "name"), names(d))
  expect_identical(cols[[1L]][["unit"]], "cm")
  # Every level of a factor, also one that no row holds.
  expect_identical(
    unlist(cols[[5L]][["type"]][["levels"]]),
    levels(iris[["Species"]])
  )
  declare_in("schema1", {
    Iris <- new_table_type("Iris", like = s)
    expect_s3_class(r8convert(d, Iris), "schema1::Iris")
    expect_identical(r8schema(Iris), Iris)
    expect_true(
      "  Sepal.Length: double or NA (cm)" %in%
        format(Iris)
    )
    expect_true("    The species." %in% format(Iris))
    expect_match(r8to_json(Iris), "\"name\":\"Iris\"", fixed = TRUE)
    # A declared column takes the name of any column.
    Ages <- new_table_type(
      "Ages",
      columns = list(`Age (years)` = type_double())
    )
    expect_identical(format(Ages)[[2L]], "  `Age (years)`: double")
    # A name outside ASCII prints in backticks, which R parses in every
    # locale.
    Sizes <- new_table_type(
      "Sizes",
      columns = setNames(list(type_double()), "gr\u00f6\u00dfe")
    )
    expect_identical(format(Sizes)[[2L]], "  `gr\u00f6\u00dfe`: double")
    expect_error(
      new_table_type("Bad", columns = list(`$x` = type_double())),
      class = "r8_error_declaration_failed"
    )
    # A declaration takes the columns of a table type by `like`, before those
    # of `columns`, and states rules and openness.
    L <- new_table_type(
      "L",
      columns = list(a = type_double()),
      rules = list(rule(a > 0))
    )
    expect_error(
      new_table_type("L2", like = L),
      class = "r8_error_copy_omits_rules"
    )
    expect_identical(
      format(new_table_type("L3", like = L, rules = list()))[-1L],
      "  a: double"
    )
    L4 <- new_table_type(
      "L4",
      like = L,
      columns = list(b = type_integer()),
      rules = list()
    )
    expect_identical(format(L4)[-1L], c("  a: double", "  b: integer"))
    expect_identical(names(L4(a = 1, b = 2L)), c("a", "b"))
    O <- new_table_type("O", columns = list(a = type_double()), open = TRUE)
    # A document of `O` with two extra columns reads back to the same value.
    o <- O(a = 1, y = "u", z = 2L)
    expect_identical(r8from_json(O, r8to_json(o)), o)
    expect_error(
      new_table_type("O2", like = O),
      class = "r8_error_copy_omits_open"
    )
    expect_identical(
      format(new_table_type("O3", like = O, open = FALSE))[-1L],
      "  a: double"
    )
    # A name of both `like` and `columns` is refused, with each such name.
    expect_error(
      new_table_type(
        "L5",
        like = L,
        columns = list(b = type_integer(), a = type_integer()),
        rules = list()
      ),
      "Column `a` of `L5` is declared twice, by `like`, `schema1::L`, and by `columns`; remove it from `columns`, or give it another name.",
      fixed = TRUE,
      class = "r8_error_column_declared_twice"
    )
    expect_error(
      new_table_type(
        "O4",
        like = s,
        columns = list(Species = type_character(), Sepal.Width = type_double())
      ),
      "Columns `Species` and `Sepal.Width` of `O4` are declared twice",
      fixed = TRUE,
      class = "r8_error_column_declared_twice"
    )
    expect_false(R8:::r8_is_registered("schema1::L5"))
    # `columns` and `fields` are named lists: a type given as either is
    # refused with the argument that takes it.
    expect_error(
      new_table_type("L6", columns = L),
      "`columns` of `L6` is a named list; `schema1::L` is a table, which new_table_type() takes as `like`.",
      fixed = TRUE,
      class = "r8_error_copy_source_kind"
    )
    expect_error(
      new_table_type("L7", columns = s),
      "new_table_type() takes as `like`",
      fixed = TRUE,
      class = "r8_error_copy_source_kind"
    )
    P <- new_struct(
      "P",
      fields = list(x = type_double(), y = field(type_double(), default = 0))
    )
    expect_error(
      new_struct("P2", fields = P),
      "`fields` of `P2` is a named list; `schema1::P` is a struct, and `extends` gives a new struct its fields.",
      fixed = TRUE,
      class = "r8_error_copy_source_kind"
    )
    expect_error(
      new_table_type("L8", like = P),
      "`like` of `L8` is a table type; `schema1::P` is a struct.",
      fixed = TRUE,
      class = "r8_error_copy_source_kind"
    )
    expect_error(new_table_type("L9", like = d), class = "r8_argument_error")
    # type_table() takes a named list of column types: a table type given as
    # `columns` is refused with itself and new_table_type(like = ), another
    # type object as no list of column types.
    e <- expect_error(
      type_table(columns = L),
      "`columns` of `type_table()` is a named list of column types; `schema1::L` is a table type.",
      fixed = TRUE,
      class = "r8_error_table_of_table_type"
    )
    expect_match(
      conditionMessage(e),
      "L is the table type itself",
      fixed = TRUE
    )
    expect_match(
      conditionMessage(e),
      "new_table_type(name = , like = L) declares a named table type of its columns",
      fixed = TRUE
    )
    expect_error(
      type_table(columns = type_table(columns = list(a = type_double()))),
      "the field type is a table type",
      fixed = TRUE,
      class = "r8_error_table_of_table_type"
    )
    expect_error(
      type_table(columns = type_double()),
      class = "r8_error_not_column_types"
    )
    expect_identical(new_struct("P3", extends = P)(x = 1)[["y"]], 0)
    expect_identical(r8schema(P(x = 1)), P)
  })
  expect_match(r8to_json(s), "\"kind\": \"table\"", fixed = TRUE)
  # An input that is not R8's is named, with the call that works.
  expect_error(r8schema(d), class = "r8_error_not_schema")
  expect_error(r8to_json(d), class = "r8_error_not_json")
  expect_error(r8to_json_schema(x), class = "r8_error_not_json_schema")
})

test_that("a table holds no row names, and r8to_raven() keeps or drops them", {
  # The default integers, the compact form or 1:n after a subset, are no row names.
  expect_identical(dim(r8to_raven(head(iris, 3L))), c(3L, 5L))
  refuses(r8to_raven(iris[51:53, ]), "rownames_refused")
  refuses(r8to_raven(mtcars), "rownames_refused")
  m <- r8to_raven(mtcars, rownames_to = "model")
  expect_identical(names(m)[1:2], c("model", "mpg"))
  expect_identical(m[["model"]], rownames(mtcars))
  expect_identical(
    r8to_raven(iris[51:53, ], rownames_to = "row")[["row"]],
    51:53
  )
  expect_identical(dim(r8to_raven(mtcars, drop_rownames = TRUE)), dim(mtcars))
  expect_identical(r8to_raven(Raven(a = 1:2)), Raven(a = 1:2))
  bad <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  bad(r8to_raven(mtcars, rownames_to = "mpg"), "column_exists")
  bad(
    r8to_raven(mtcars, rownames_to = "m", drop_rownames = TRUE),
    "value_problems_argument"
  )
  bad(
    r8to_raven(mtcars, rownames_to = TRUE),
    "value_problems_argument"
  )
  # A table field takes a raven with its rows.
  S <- declare_in("rn1", {
    new_struct(
      "S",
      fields = list(t = type_table(columns = list(a = type_double())))
    )
  })
  expect_identical(nrow(converted(S(t = Raven(a = c(1, 2))))[["t"]]), 2L)
  # r8columns() writes a column's type with its levels.
  expect_match(
    r8columns(r8to_raven(head(iris, 2L)))[["type"]][[5L]],
    "factor {\"setosa\", \"versicolor\", \"virginica\"}",
    fixed = TRUE
  )
})

test_that("a raven's column of doubles admits Inf and NaN", {
  d <- data.frame(ratio = c(1, Inf, NaN), b = c(2, 3, 4))
  permissive <- "double or NA"
  r <- r8to_raven(d)
  expect_identical(r$ratio, d$ratio)
  expect_identical(r8columns(r)[["type"]], rep(permissive, 2L))
  # A column computed without a type is the same.
  x <- Raven(v = c(1, 1000))
  expect_identical(r8set(x, list(e = calc(exp(v))))$e, c(exp(1), Inf))
  # A type equal to the most permissive type of its kind stores nothing.
  plain <- Raven(ratio = c(1, NA, 3), b = c(2, 3, 4))
  same <- r8to_raven(
    plain,
    types = list(ratio = type_double(allow_missing = TRUE))
  )
  expect_identical(r8hash(same), r8hash(plain))
  # It converts the numbers of the other storage, a change that the type
  # determines and no message states, and then stores nothing: the raven is the
  # one made of the converted numbers, also in a file, beside a stored type.
  at_least <- type_integer(min = 0L)
  same_raven <- function(x, y) {
    expect_type(x$x, typeof(y$x))
    expect_true(r8equal(x, y))
    expect_identical(r8hash(x), r8hash(y))
  }
  retyped <- function(given, type, made) {
    x <- unconverted(r8to_raven(given, types = list(x = type, k = at_least)))
    y <- r8to_raven(made, types = list(k = at_least))
    same_raven(x, y)
    rds <- tempfile(fileext = ".rds")
    r8d <- tempfile(fileext = ".r8d")
    on.exit(unlink(c(rds, r8d)))
    saveRDS(x, rds)
    same_raven(readRDS(rds), y)
    r8write(x, r8d, verbosity = 0L)
    same_raven(r8read(r8d, verbosity = 0L), y)
  }
  integers <- data.frame(x = c(1L, NA), k = 1:2)
  doubles <- data.frame(x = c(1, NA), k = 1:2)
  widest <- type_double(allow_missing = TRUE)
  for (given in list(integers, r8to_raven(integers))) {
    retyped(given, type_r_double(), doubles)
    retyped(given, widest, doubles)
  }
  for (given in list(doubles, r8to_raven(doubles))) {
    retyped(given, type_integer(allow_missing = TRUE), integers)
  }
  # A default of another kind than the cells is refused.
  for (type in list(
    type_date(allow_missing = TRUE),
    type_posixct(allow_missing = TRUE)
  )) {
    for (x in list(1L, 1)) {
      expect_error(
        r8to_raven(Raven(x = x), types = list(x = type)),
        class = "r8_error_value_problems"
      )
    }
  }
  # A column of texts that R marks as ASCII is read from the marks; one with
  # another string is read string by string, so bytes that are no text are
  # refused, and Latin-1 is text.
  bytes <- rawToChar(as.raw(c(0xff, 0xfe)))
  Encoding(bytes) <- "bytes"
  expect_error(
    r8to_raven(data.frame(s = c(rep("a", 100L), bytes))),
    class = "r8_error_value_problems"
  )
  latin1 <- rawToChar(as.raw(c(0x63, 0x61, 0x66, 0xe9)))
  Encoding(latin1) <- "latin1"
  r <- r8to_raven(data.frame(s = c("a", latin1)))
  expect_identical(enc2utf8(r$s[[2L]]), "caf\u00e9")
  s <- r8summarize(
    Raven(g = c("a", "a", "b"), v = c(1, 1000, 2)),
    list(m = calc(max(exp(v)), type = type_double())),
    by = "g"
  )
  expect_identical(s$m, c(Inf, exp(2)))
  bad <- function(expr, code) {
    expect_error(expr, class = paste0("r8_error_", code))
  }
  bad(calc(exp(v), type = type_vec(type_double())), "not_column_type")
  bad(
    r8to_raven(d, types = list(nope = type_double())),
    "unknown_column"
  )
  bad(r8to_raven(d, types = list(ratio = 1)), "not_column_type")
  bad(
    r8to_raven(d, types = list(ratio = type_vec(type_double()))),
    "not_column_type"
  )
  bad(r8to_raven(d, types = list(type_double())), "argument_unnamed")
  bad(r8to_raven(d, types = type_double()), "not_column_types")
  e <- tryCatch(
    r8to_raven(d, types = list(ratio = 1)),
    error = identity
  )
  expect_match(
    conditionMessage(e),
    "`types$ratio` must be a column type, not a number.",
    fixed = TRUE
  )
  # A name that is not syntactic is written as R writes it, and a repeated
  # name is refused by the column.
  e <- tryCatch(
    r8to_raven(
      data.frame(`a b` = 1, check.names = FALSE),
      types = list(`a b` = 1)
    ),
    error = identity
  )
  expect_match(conditionMessage(e), "`types$`a b``", fixed = TRUE)
  bad(
    r8to_raven(d, types = list(ratio = type_double(), ratio = type_double())),
    "name_repeated"
  )
})

test_that("a raven keeps a column type that says less than its vector's", {
  d <- data.frame(ratio = c(1, Inf, NaN), b = c(2, 3, 4))
  permissive <- "double or NA"
  # A type of finite numbers refuses them; operations, documents, saved values,
  # and the hash keep it.
  finite <- list(
    ratio = type_double(
      exclusive_min = -Inf,
      exclusive_max = Inf,
      allow_missing = TRUE
    )
  )
  less <- "double (-Inf, Inf) or NA"
  expect_error(r8to_raven(d, types = finite), class = "r8_error_value_problems")
  f <- r8to_raven(
    data.frame(ratio = c(1, NA, 3), b = c(2, 3, 4)),
    types = finite
  )
  expect_identical(r8columns(f)[["type"]], c(less, permissive))
  expect_identical(r8columns(f[2:3, ])[["type"]][[1L]], less)
  expect_true(r8equal(r8from_json(R8::Raven, r8to_json(f)), f))
  expect_true(r8equal(unserialize(serialize(f, NULL)), f))
  plain <- Raven(ratio = c(1, NA, 3), b = c(2, 3, 4))
  expect_false(identical(r8hash(f), r8hash(plain)))
  expect_error(rbind(f, plain), class = "r8_error_bind_column")
})

test_that("a table of 64 columns or more prints", {
  wide <- r8to_raven(as.data.frame(matrix(seq_len(5L * 70L) + 0, 5L)))
  expect_match(format(wide)[[1L]], "5 rows", fixed = TRUE)
  expect_true(is_value(wide))
})

test_that("r8from_json() puts the declared columns first, in the order of their declarations, then the extra columns in the order of `$order`", {
  D <- new_table_type(
    "Dord",
    columns = list(a = type_double(), b = type_integer()),
    open = TRUE
  )
  x <- r8set(D(a = 1, b = 2L, z = 3, y = "u"), unit = c(z = "mg"))
  doc <- r8to_json(x)
  members <- '"a":[1],"b":[2],"z":[3],"y":["u"]'
  expect_match(doc, members, fixed = TRUE)
  # The document holds its extra columns first, out of the order of `$order`,
  # and its declared columns out of the order of their declarations.
  moved <- sub(members, '"y":["u"],"z":[3],"b":[2],"a":[1]', doc, fixed = TRUE)
  expect_identical(r8from_json(D, moved), x)
})

test_that("r8set() marks a column of a raven as unique, checks it, and removes the mark", {
  marks <- function(x) {
    about <- r8columns(x)
    about$name[about$unique]
  }
  x <- Raven(id = 1:3, code = c("a", NA, NA), arm = factor(c("p", "q", "p")))
  expect_identical(marks(x), character())
  y <- r8set(x, unique = c(id = TRUE, code = TRUE))
  expect_identical(marks(y), c("id", "code"))
  expect_identical(marks(r8set(y, unique = c(id = FALSE))), "code")
  expect_identical(marks(r8set(y, unit = c(id = "1"))), c("id", "code"))
  refuses(r8set(x, unique = c(arm = TRUE)), "value_problems")
  refuses(r8set(x, unique = c(nid = TRUE)), "unknown_column")
  for (wrong in list(NA, TRUE, c(id = NA), c(id = "yes"))) {
    refuses(r8set(x, unique = wrong), "not_column_marks")
  }
  # The schema of the raven declares the mark, which no call states for a declared column.
  S <- r8schema(y)
  Codes <- declare_in("tbunique", {
    new_table_type(
      "Codes",
      columns = list(id = column(type_integer(), unique = TRUE))
    )
  })
  v <- Codes(id = 1:2)
  expect_identical(marks(v), "id")
  refuses(r8set(v, unique = c(id = FALSE)), "facts_of_declared")
  expect_match(paste(format(S), collapse = " "), "unique", fixed = TRUE)

  # A document keeps the mark, and a read checks it.
  text <- r8to_json(y)
  back <- r8from_json(Raven, text)
  expect_identical(marks(back), c("id", "code"))
  expect_identical(back, y)
  broken <- sub('"id":[1,2,3]', '"id":[1,2,2]', text, fixed = TRUE)
  expect_false(identical(broken, text))
  refuses(r8from_json(Raven, broken), "value_problems")

  # A row, a cell, and a bind that repeat a value are refused with the way out.
  way <- ", unique = c(\"id\" = FALSE)) removes the mark"
  written <- y
  refused <- list(
    refuses(y[c(1, 1), ], "value_problems"),
    refuses(rbind(y, y), "value_problems"),
    refuses(written[1, "id"] <- 3L, "value_problems"),
    refuses(written$id <- c(1L, 1L, 2L), "value_problems")
  )
  for (e in refused) {
    expect_match(conditionMessage(e), way, fixed = TRUE)
  }
  expect_identical(written, y)
  expect_identical(marks(y[3:1, ]), c("id", "code"))
  expect_identical(marks(r8filter(y, rule(id > 1L))), c("id", "code"))
  expect_identical(nrow(y[c(2, 2), "code"]), 2L)
  z <- r8set(
    Raven(id = 4L, code = "b", arm = factor("p", c("p", "q"))),
    unique = c(id = TRUE, code = TRUE)
  )
  expect_identical(marks(rbind(y, z)), c("id", "code"))
  refuses(rbind(y, r8set(z, unique = c(id = FALSE))), "bind_column")

  # New cells lose the mark with a message, unless the call states it.
  m <- expect_message(
    lost <- r8set(y, list(id = 4:6)),
    class = "r8_info_facts_dropped"
  )
  expect_match(conditionMessage(m), "its mark `unique`", fixed = TRUE)
  expect_identical(marks(lost), "code")
  expect_no_message(kept <- r8set(y, list(id = 4:6), unique = c(id = TRUE)))
  expect_identical(marks(kept), c("id", "code"))
  refuses(
    r8set(y, calcs(id = id * 0L), unique = c(id = TRUE)),
    "value_problems"
  )

  # A dry run checks the column and lists the marks.
  facts <- r8dry_run(r8set(y, unique = c(id = FALSE)))$facts
  expect_identical(facts$fact, "unique")
  expect_identical(c(facts$from, facts$to), c("true", NA))
  refuses(r8dry_run(r8set(x, unique = c(arm = TRUE))), "value_problems")

  # A sensitive column shows no value that repeats.
  hidden <- r8set(Raven(mrn = c("k-1", "k-1")), sensitive = c(mrn = TRUE))
  e <- refuses(r8set(hidden, unique = c(mrn = TRUE)), "value_problems")
  expect_no_match(conditionMessage(e), "k-1", fixed = TRUE)
})
