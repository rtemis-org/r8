# test-185-pivot.R
# ::R8::
# 2026- EDG rtemis.org

# r8pivot(): the values of a column spread across new columns, one row for
# each group of the id columns. The core checks the call, places each row in
# its cell, computes the aggregates, and decides the result's columns, type,
# and rules (`rtemis_r8::table::reshape::pivot`); the conformance corpus
# (`conformance/reshape/pivot.json`) has the semantics of each form of the
# call and each refusal, which R runs below. These tests hold what R adds: the
# cells of R's vectors of each kind, `fill` in each storage, the aggregates
# with the typed functions that they call, the result's facts, the messages,
# and the dry run, the plan, and the benchmark of a call.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

labs <- function() {
  Raven(
    patient_id = c(1L, 1L, 2L, 2L, 3L),
    test = c("hba1c", "ldl", "hba1c", "ldl", "hba1c"),
    value = c(6.1, 130, 7.4, 98, 5.8)
  )
}

# The value of `expr` and the messages that it raises, by condition class,
# each muffled.
pivot_said <- function(expr) {
  out <- list(types = character(), rules = character(), default = character())
  value <- withCallingHandlers(
    expr,
    r8_types = function(m) {
      out$types <<- c(out$types, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    r8_rules = function(m) {
      out$rules <<- c(out$rules, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    r8_default = function(m) {
      out$default <<- c(out$default, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  c(list(value = value), out)
}

# The R call of an expression of the corpus, a node of the rule dialect of
# one operator and its arguments, a variable as its name.
logic_call <- function(l) {
  op <- names(l)[[1L]]
  args <- l[[1L]]
  # A path, its names in order.
  if (identical(op, "val")) {
    names <- unlist(args)
    out <- as.name(names[[1L]])
    for (n in names[-1L]) {
      out <- call("$", out, as.name(n))
    }
    return(out)
  }
  # A node or a scalar is the operator's one argument.
  if (!is.list(args) || !is.null(names(args))) {
    args <- list(args)
  }
  as.call(c(
    list(as.name(op)),
    lapply(args, function(a) {
      if (is.list(a)) logic_call(a) else a
    })
  ))
}

# A cell of a result or of a case as text, as `cell_text()` gives it.
pivot_cells <- function(col) {
  if (is.list(col) && !is.null(names(col)) && "codes" %in% names(col)) {
    levels <- unlist(col[["levels"]])
    return(vapply(
      col[["codes"]],
      function(k) if (is.null(k)) NA_character_ else levels[[k]],
      ""
    ))
  }
  vapply(col, cell_text, "")
}

test_that("R pivots the tables of the corpus as the crate pivots them", {
  dir <- corpus_dir("reshape")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suite <- corpus_suites(dir)[["pivot.json"]]
  ns <- suite[["ir"]][["namespace"]]
  for (t in suite[["ir"]][["types"]]) {
    expect_null(r8_declare_type(t, ns, paste0(ns, "::", t[["name"]])))
  }
  versions <- list()
  for (t in suite[["ir"]][["types"]]) {
    versions[[paste0(ns, "::", t[["name"]])]] <- t[["version"]]
  }
  value_of <- function(doc, type) {
    doc <- c(
      list(
        `$type` = type,
        `$types` = stats::setNames(list(versions[[type]]), type)
      ),
      doc
    )
    res <- r8_value_from_document(corpus_json(doc), type, FALSE)
    expect_null(res[["errors"]])
    res[["value"]]
  }
  strings <- function(v) if (!is.null(v)) as.character(unlist(v))
  ran <- 0L
  report <- corpus_report("pivot", "pivot")
  report$run(
    for (case in suite[["cases"]]) {
      report$start("reshape/pivot.json", case)
      id <- case[["id"]]
      o <- case[["options"]]
      x <- value_of(case[["input"]], case[["type"]])
      aggregates <- if (!is.null(o[["aggregates"]])) {
        stats::setNames(
          lapply(o[["aggregates"]], function(a) {
            do.call(calc, list(logic_call(a[["expr"]])))
          }),
          vapply(o[["aggregates"]], `[[`, "", "name")
        )
      }
      # A whole number of the corpus is an integer, as a count's `fill`; a
      # factor states its levels and codes, and a text is a date-time where the
      # value column is one.
      fill <- o[["fill"]]
      if (is.list(fill)) {
        fill <- factor(pivot_cells(fill), unlist(fill[["levels"]]))
      } else if (
        !is.null(fill) &&
          !is.null(o[["values_from"]]) &&
          inherits(x[[o[["values_from"]][[1L]]]], "POSIXct")
      ) {
        fill <- as.POSIXct(fill, "UTC", format = "%Y-%m-%dT%H:%M:%OSZ")
      }
      by <- if (!is.null(o[["by"]])) strings(o[["by"]]) else NULL
      if (!is.null(o[["by"]]) && length(o[["by"]]) == 0L) {
        by <- character()
      }
      max_columns <- o[["max_columns"]]
      # The call of the case, its arguments in place, so that `r8dry_run()`
      # and `r8explain()` read it as written.
      pivot_call <- function(verbosity) {
        bquote(r8pivot(
          x,
          .(o[["names_from"]]),
          values_from = .(strings(o[["values_from"]])),
          aggregates = aggregates,
          by = .(by),
          fill = .(fill),
          separator = .(o[["separator"]] %||% "_"),
          n_threads = 2L,
          verbosity = .(verbosity)
        ))
      }
      # `expr` evaluated under the case's settings `pivot_max_columns` and
      # `memory_limit`.
      with_max <- function(expr) {
        op <- options(
          r8.pivot_max_columns = max_columns,
          r8.memory_limit = o[["memory_limit"]]
        )
        on.exit(options(op))
        expr
      }
      call <- function(verbosity = 0L) with_max(eval(pivot_call(verbosity)))
      dry_run <- function() {
        with_max(eval(bquote(r8dry_run(.(pivot_call(0L))))))
      }
      explain <- function() {
        with_max(eval(bquote(r8explain(.(pivot_call(0L))))))
      }
      expect <- case[["expect"]]
      # An entry without a value refuses the call, and its dry run and its
      # plan, which compute no aggregate, do not refuse.
      nv <- expect[["no_value"]]
      if (!is.null(nv)) {
        expect_s3_class(dry_run(), "R8::Changes")
        e <- tryCatch(call(), error = identity)
        expect_s3_class(e, "r8_error_expression_no_value")
        expect_identical(
          endsWith(e$headline, "over no rows."),
          nv[["no_rows"]],
          info = id
        )
        expect_match(e$headline, paste0("`", nv[["entry"]], "`"), fixed = TRUE)
        ran <- ran + 1L
        next
      }
      if (!is.null(expect[["refused"]])) {
        for (f in list(call, dry_run, explain)) {
          e <- tryCatch(f(), error = identity)
          expect_true(
            inherits(e, paste0("r8_error_", expect[["refused"]])),
            info = paste(id, conditionMessage(e))
          )
        }
        ran <- ran + 1L
        next
      }
      with_max(expect_corpus_nan(pivot_call(0L), expect[["nan"]], id))
      d <- dry_run()
      expect_identical(
        d$rows_after,
        length(expect[["columns"]][[1L]]),
        info = id
      )
      dw <- expect[["dry_run"]]
      if (!is.null(dw)) {
        expect_identical(d$rows, as.integer(dw[["rows"]]), info = id)
        ch <- as.data.frame(d$columns)
        for (k in c("column", "to", "change", "type", "type_to")) {
          expect_identical(
            ch[[k]],
            r_types(vapply(dw[["columns"]], function(c) cell_text(c[[k]]), "")),
            info = paste(id, "dry run", k)
          )
        }
        expect_identical(d$pivot$names, strings(dw[["names"]]), info = id)
        expect_identical(d$pivot$cells, as.double(dw[["cells"]]), info = id)
        expect_identical(
          d$pivot$cells_absent,
          as.double(dw[["cells_absent"]]),
          info = id
        )
        expect_identical(d$pivot$by_default, dw[["by_default"]], info = id)
        r <- as.data.frame(d$pivot$rules)
        # R counts a rule's position from 1, and the corpus from 0.
        expect_identical(
          r$position,
          vapply(
            dw[["rules"]],
            function(x) as.integer(x[["position"]]) + 1L,
            0L
          ),
          info = id
        )
        expect_identical(
          r$id,
          vapply(dw[["rules"]], function(x) cell_text(x[["id"]]), ""),
          info = id
        )
        expect_identical(
          r$kept,
          vapply(dw[["rules"]], function(x) x[["kept"]], NA),
          info = id
        )
      }
      out <- pivot_said(
        if (is.null(expect[["nan"]])) call(1L) else computed_nan(call(1L))
      )
      json <- corpus_document(out$value)
      want <- expect[["columns"]]
      expect_identical(
        names(json)[!startsWith(names(json), "$")],
        names(want),
        info = id
      )
      for (k in names(want)) {
        expect_identical(
          pivot_cells(json[[k]]),
          vapply(want[[k]], cell_text, ""),
          info = paste(id, k)
        )
      }
      for (k in names(expect[["levels"]])) {
        expect_identical(
          levels(out$value[[k]]),
          strings(expect[["levels"]][[k]]),
          info = paste(id, k)
        )
      }
      if (!is.null(expect[["unique"]])) {
        cols <- r8columns(out$value)
        expect_identical(
          cols$name[cols$unique],
          strings(expect[["unique"]]),
          info = id
        )
      }
      # The new columns that store the optional form of their source's type,
      # which the message lists.
      optional <- vapply(expect[["optional"]], function(p) p[[1L]], "")
      if (length(optional) > 0L) {
        expect_length(out$types, 1L)
        for (k in optional) {
          expect_match(out$types, paste0("`", k, "`"), fixed = TRUE, info = id)
        }
      }
      if (!is.null(expect[["by_default"]])) {
        expect_length(out$default, 1L)
        for (k in strings(expect[["by_default"]])) {
          expect_match(
            out$default,
            paste0("`", k, "`"),
            fixed = TRUE,
            info = id
          )
        }
      }
      ran <- ran + 1L
    }
  )
  report$close()
  expect_identical(ran, length(suite[["cases"]]))
})

test_that("r8pivot() gives one row for each group and one column for each name, in r8sort() order", {
  w <- r8pivot(labs(), "test", values_from = "value", by = "patient_id")
  expect_s3_class(w, "R8::Raven")
  expect_identical(names(w), c("patient_id", "hba1c", "ldl"))
  expect_identical(w$patient_id, 1:3)
  expect_identical(w$hba1c, c(6.1, 7.4, 5.8))
  expect_identical(w$ldl, c(130, 98, NA))
  # Integers and dates name the columns by their text, in their order.
  x <- Raven(
    id = c(1L, 1L, 2L),
    visit = c(2L, 10L, 2L),
    day = as.Date("2026-01-05") + c(1, 0, 1),
    v = c(1, 2, 3)
  )
  expect_identical(
    names(r8pivot(x, "visit", values_from = "v", by = "id")),
    c("id", "2", "10")
  )
  expect_identical(
    names(r8pivot(x, "day", values_from = "v", by = "id")),
    c("id", "2026-01-05", "2026-01-06")
  )
  # A closed factor gives every level, in the order of its levels.
  f <- Raven(
    id = c(1L, 2L),
    window = factor(c("6-12h", "0-6h"), levels = c("0-6h", "6-12h", "12-24h")),
    v = c(1, 2)
  )
  w <- r8pivot(f, "window", values_from = "v", by = "id")
  expect_identical(names(w), c("id", "0-6h", "6-12h", "12-24h"))
  expect_identical(w$`12-24h`, c(NA_real_, NA_real_))
  # `character(0)` gives one row.
  one <- r8pivot(
    labs(),
    "test",
    aggregates = calcs(n = n()),
    by = character()
  )
  expect_identical(as.data.frame(one), data.frame(hba1c = 3L, ldl = 2L))
})

test_that("the cells of each kind of column are gathered, with R's missing element where no row gives one", {
  x <- Raven(
    id = c(1L, 1L, 2L),
    k = c("a", "b", "a"),
    flag = c(TRUE, FALSE, NA),
    n = c(1L, 2L, 3L),
    d = c(1.5, NaN, 3.5),
    t = c("x", "y", NA),
    day = as.Date("2026-01-05") + 0:2,
    at = as.POSIXct(c(0, 3600, 7200), origin = "1970-01-01", tz = "UTC"),
    f = factor(c("lo", "hi", "lo"), levels = c("lo", "hi"))
  )
  w <- r8pivot(
    x,
    "k",
    values_from = c("flag", "n", "d", "t", "day", "at", "f"),
    by = "id"
  )
  expect_identical(w$flag_a, c(TRUE, NA))
  expect_identical(w$flag_b, c(FALSE, NA))
  expect_identical(w$n_a, c(1L, 3L))
  expect_identical(w$n_b, c(2L, NA))
  expect_identical(w$d_b, c(NaN, NA))
  expect_identical(w$t_a, c("x", NA))
  expect_identical(w$t_b, c("y", NA))
  expect_identical(w$day_b, as.Date(c("2026-01-06", NA)))
  expect_identical(attr(w$at_a, "tzone"), "UTC")
  expect_identical(as.double(w$at_b), c(3600, NA))
  expect_identical(w$f_b, factor(c("hi", NA), levels = c("lo", "hi")))
})

test_that("fill gives the cells that no row gives its value, in each column's storage", {
  w <- r8pivot(
    labs(),
    "test",
    values_from = "value",
    by = "patient_id",
    fill = 0
  )
  expect_identical(w$ldl, c(130, 98, 0))
  x <- Raven(
    id = c(1L, 1L, 2L),
    k = c("a", "b", "a"),
    t = c("x", "y", "z"),
    day = as.Date("2026-01-05") + 0:2
  )
  expect_identical(
    r8pivot(x, "k", values_from = "t", by = "id", fill = "none")$b,
    c("y", "none")
  )
  expect_identical(
    r8pivot(
      x,
      "k",
      values_from = "day",
      by = "id",
      fill = as.Date("2026-01-01")
    )$b,
    as.Date(c("2026-01-06", "2026-01-01"))
  )
  # A factor's fill is a factor: a closed factor's of its levels, and an open
  # factor's level outside its levels comes after them.
  f <- Raven(
    id = c(1L, 1L, 2L),
    k = c("a", "b", "a"),
    r = factor(c("lo", "hi", "lo"), levels = c("lo", "hi"))
  )
  expect_identical(
    r8pivot(
      f,
      "k",
      values_from = "r",
      by = "id",
      fill = factor("lo", levels = c("lo", "hi"))
    )$b,
    factor(c("hi", "lo"), levels = c("lo", "hi"))
  )
  # A text that names a level is that level, with the message of a typed
  # argument; a text that names none is refused.
  expect_message(
    expect_identical(
      r8pivot(f, "k", values_from = "r", by = "id", fill = "lo")$b,
      factor(c("hi", "lo"), levels = c("lo", "hi"))
    ),
    "`fill`: a string stored as a level of a factor [stored_as_factor]",
    fixed = TRUE,
    class = "r8_conversion"
  )
  refuses(
    r8pivot(f, "k", values_from = "r", by = "id", fill = "mid"),
    "pivot_fill"
  )
  # A whole double for an integer column is an integer, with its message.
  n <- Raven(id = c(1L, 1L, 2L), k = c("a", "b", "a"), n = c(4L, 5L, 6L))
  expect_message(
    expect_identical(
      r8pivot(n, "k", values_from = "n", by = "id", fill = 0)$b,
      c(5L, 0L)
    ),
    "`fill`: a whole double stored as an integer [stored_as_integer]",
    fixed = TRUE,
    class = "r8_conversion"
  )
  open <- r8to_raven(f, types = list(r = type_factor_open()), verbosity = 0L)
  expect_identical(
    r8pivot(open, "k", values_from = "r", by = "id", fill = factor("none"))$b,
    factor(c("hi", "none"), levels = c("lo", "hi", "none"))
  )
  # An open factor's fill that names one of its levels takes its code, and an
  # ordered factor's fill keeps the order of its levels.
  expect_identical(
    r8pivot(open, "k", values_from = "r", by = "id", fill = factor("lo"))$b,
    factor(c("hi", "lo"), levels = c("lo", "hi"))
  )
  o <- Raven(
    id = c(1L, 1L, 2L),
    k = c("a", "b", "a"),
    r = factor(c("lo", "hi", "lo"), levels = c("lo", "hi"), ordered = TRUE)
  )
  lo <- factor("lo", levels = c("lo", "hi"), ordered = TRUE)
  expect_identical(
    r8pivot(o, "k", values_from = "r", by = "id", fill = lo)$b,
    factor(c("hi", "lo"), levels = c("lo", "hi"), ordered = TRUE)
  )
  open_o <- r8to_raven(
    o,
    types = list(r = type_factor_open(ordered = TRUE)),
    verbosity = 0L
  )
  none <- factor("none", ordered = TRUE)
  expect_identical(
    r8pivot(open_o, "k", values_from = "r", by = "id", fill = none)$b,
    factor(c("hi", "none"), levels = c("lo", "hi", "none"), ordered = TRUE)
  )
  # A column that R holds in no array, an ALTREP vector, takes `fill` in its
  # storage.
  s <- Raven(id = c(1L, 1L, 2L), k = c("a", "b", "a"), s = seq_len(3L))
  expect_identical(
    r8pivot(s, "k", values_from = "s", by = "id", fill = 0L)$b,
    c(2L, 0L)
  )
  # A fill that a column's type does not admit is refused, naming the column.
  e <- refuses(
    r8pivot(
      labs(),
      "test",
      values_from = "value",
      by = "patient_id",
      fill = "0"
    ),
    "pivot_fill"
  )
  expect_match(conditionMessage(e), "`hba1c`", fixed = TRUE)
})

test_that("a fill that R holds lazily keeps its value, whatever holds the value column", {
  # `as.character()` of integers gives an ALTREP vector, which R converts
  # element by element where it is read.
  lazy <- function(x) as.character(x)
  held <- function(x) c(as.character(x), "")[seq_along(x)]
  expect_representation(lazy(0L), "altrep")
  expect_representation(held(0L), "plain")
  wide <- function(v, fill, ...) {
    x <- Raven(id = c(1L, 1L, 2L), k = c("a", "b", "a"), v = v)
    r8pivot(x, "k", by = "id", ..., fill = fill)$b
  }
  for (v in list(lazy, held)) {
    for (f in list(lazy, held)) {
      expect_identical(wide(v(1:3), f(0L), values_from = "v"), c("2", "0"))
    }
  }
  # A factor, one with levels that R holds lazily, and dates keep their fill.
  r <- factor(c("lo", "hi", "lo"), levels = c("lo", "hi"))
  expect_identical(
    wide(r, factor("lo", levels = c("lo", "hi")), values_from = "v"),
    factor(c("hi", "lo"), levels = c("lo", "hi"))
  )
  codes <- structure(seq_len(3L), levels = lazy(4:6), class = "factor")
  expect_identical(
    wide(codes, factor("4", levels = lazy(4:6)), values_from = "v"),
    factor(c("5", "4"), levels = c("4", "5", "6"))
  )
  days <- structure(as.numeric(1:3), class = "Date")
  expect_identical(
    wide(days, as.Date("2026-01-01"), values_from = "v"),
    as.Date(c("1970-01-03", "2026-01-01"))
  )
  # An aggregate of texts takes a lazy fill too.
  expect_identical(
    wide(held(1:3), lazy(0L), aggregates = calcs(first(v))),
    c("2", "0")
  )
})

test_that("aggregates reduce the rows of each cell, and a cell without rows takes the aggregate of no rows", {
  x <- Raven(
    patient_id = c(1L, 1L, 1L, 2L, 3L),
    test = c("hba1c", "hba1c", "ldl", "hba1c", "ldl"),
    value = c(6, 7, 130, 7.4, 98)
  )
  w <- r8pivot(
    x,
    "test",
    by = "patient_id",
    aggregates = calcs(n = n(), mean(value), sum(value))
  )
  expect_identical(
    names(w),
    c(
      "patient_id",
      "n_hba1c",
      "n_ldl",
      "value_mean_hba1c",
      "value_mean_ldl",
      "value_sum_hba1c",
      "value_sum_ldl"
    )
  )
  expect_identical(w$n_hba1c, c(2L, 1L, 0L))
  expect_identical(w$n_ldl, c(1L, 0L, 1L))
  expect_identical(w$value_mean_hba1c, c(6.5, 7.4, NA))
  expect_identical(w$value_sum_ldl, c(130, 0, 98))
  # One entry names each column by its name alone; `fill` replaces the
  # aggregate of no rows.
  w <- r8pivot(
    x,
    "test",
    by = "patient_id",
    aggregates = calcs(n()),
    fill = -1L
  )
  expect_identical(names(w), c("patient_id", "hba1c", "ldl"))
  expect_identical(w$ldl, c(1L, -1L, 1L))
  # `fill` takes the storage of each aggregate's column: a whole double the
  # integers of n(), and the doubles of mean().
  w <- converted(r8pivot(
    x,
    "test",
    by = "patient_id",
    aggregates = calcs(n = n(), m = mean(value)),
    fill = 0
  ))
  expect_identical(w$n_ldl, c(1L, 0L, 1L))
  expect_identical(w$m_hba1c, c(6.5, 7.4, 0))
  # An each() leaves out the names column and the id columns.
  y <- Raven(
    id = c(1L, 1L, 2L),
    k = c("a", "b", "a"),
    sbp = c(120, 130, 125),
    dbp = c(80, 85, 82)
  )
  w <- r8pivot(
    y,
    "k",
    by = "id",
    aggregates = list(calc(max(each(base_type = "double"))))
  )
  expect_identical(
    names(w),
    c("id", "sbp_max_a", "sbp_max_b", "dbp_max_a", "dbp_max_b")
  )
  # Aggregates and values_from exclude each other.
  refuses(
    r8pivot(y, "k", by = "id", values_from = "sbp", aggregates = calcs(n())),
    "pivot_values_both"
  )
  refuses(r8pivot(y, "k", by = "id"), "pivot_values_none")
  # `by` inside the list of aggregates names r8pivot().
  e <- refuses(
    r8pivot(y, "k", aggregates = list(calc(n()), by = "id")),
    "by_in_aggregates"
  )
  expect_match(conditionMessage(e), "to r8pivot() as an argument", fixed = TRUE)
  # `by` written inside calcs() is an entry of a text, refused the same way.
  e <- refuses(
    r8pivot(y, "k", aggregates = calcs(n(), by = "id")),
    "by_in_aggregates"
  )
  expect_match(conditionMessage(e), "`by = \"id\"` to r8pivot()", fixed = TRUE)
  refuses(
    r8pivot(y, "k", by = "id", aggregates = calc(n())),
    "aggregates_not_list"
  )
})

test_that("an aggregate that is NaN over no rows counts the cells without rows, with fill as the fix", {
  x <- Raven(
    id = c(1L, 1L, 2L),
    k = c("a", "b", "a"),
    v = c(1.5, 2, 3)
  )
  # `id` 2 has no row at `b`: sum(v) / n() over no rows divides 0 by 0,
  # though every cell with rows has a value.
  m <- expect_message(
    w <- r8pivot(x, "k", by = "id", aggregates = calcs(r = sum(v) / n())),
    class = "r8_info_calculation_nan"
  )
  expect_identical(w$b, c(2, NaN))
  expect_identical(
    conditionMessage(m),
    paste0(
      "`r` is NaN in the cell without rows, where 0 was divided by 0. [calculation_nan]\n",
      "  Suggestion: give `fill`, the value of the cells without rows\n"
    )
  )
  # Its dry run builds no column and succeeds.
  expect_s3_class(
    r8dry_run(r8pivot(x, "k", by = "id", aggregates = calcs(r = sum(v) / n()))),
    "R8::Changes"
  )
  # `fill` gives the cell, and the aggregate of no rows is not computed.
  w <- r8pivot(
    x,
    "k",
    by = "id",
    aggregates = calcs(r = sum(v) / n()),
    fill = 0
  )
  expect_identical(w$b, c(2, 0))
  # The cells with rows without a value are counted, and the first is named
  # by its group.
  e <- refuses(
    r8pivot(x, "k", by = "id", aggregates = calcs(r = n() %/% (n() - 1L))),
    "expression_no_value"
  )
  expect_identical(e$headline, "`r` has no value in 3 groups.")
  expect_match(e$received$text, "in the group `id` = 1", fixed = TRUE)
})

test_that("an aggregate calls a typed function for each cell, and its failure names the cell", {
  op <- options(r8.namespace = "pivots")
  on.exit(options(op))
  spread <- new_function(
    "spread",
    function(v = arg(type_vec(type_double()))) {
      if (length(v) == 0L) {
        stop("no values")
      }
      max(v) - min(v)
    },
    return_type = type_double()
  )
  x <- Raven(
    id = c(1L, 1L, 1L, 2L),
    k = c("a", "a", "b", "a"),
    v = c(1, 4, 2, 5)
  )
  # `fill` gives the cell of `id` 2 and `b`, which no row gives, without the
  # call over no rows.
  w <- ran_in_r(r8pivot(
    x,
    "k",
    by = "id",
    aggregates = list(s = calc(spread(v))),
    fill = -1
  ))
  expect_identical(w$a, c(3, 0))
  expect_identical(w$b, c(0, -1))
  # The plan names the typed function, whose body in R makes the engine
  # "rust+r", and identifies it.
  p <- r8explain(r8pivot(
    x,
    "k",
    by = "id",
    aggregates = list(s = calc(spread(v))),
    fill = -1
  ))
  expect_identical(p$engine, "rust+r")
  called <- p$nodes[[1L]]$meta$functions[[1L]]
  # Inside R8's namespace, the test's function is declared in `R8`.
  expect_identical(called$name, attr(spread, "r8_function"))
  expect_identical(called$language, "r")
  expect_true(!is.null(called$package) || !is.null(called$body_hash))
  # Without `fill`, the cell takes the call over no rows, here an error.
  e <- expect_error(
    ran_in_r(r8pivot(
      x,
      "k",
      by = "id",
      aggregates = list(s = calc(spread(v)))
    )),
    class = "r8_error_calc_call_failed"
  )
  expect_match(
    conditionMessage(e),
    "::spread()` over no rows, which failed.",
    fixed = TRUE
  )
  expect_match(conditionMessage(e), "no values", fixed = TRUE)
  # A call over the rows of a cell names the cell by its id and its name.
  fails <- new_function(
    "fails",
    function(v = arg(type_vec(type_double()))) {
      if (length(v) > 1L) {
        stop("too many")
      }
      1
    },
    return_type = type_double()
  )
  e <- expect_error(
    ran_in_r(r8pivot(
      x,
      "k",
      by = "id",
      aggregates = list(f = calc(fails(v))),
      fill = 0
    )),
    class = "r8_error_calc_call_failed"
  )
  expect_match(
    conditionMessage(e),
    "in the group `id` = 1, `k` = \"a\", which failed.",
    fixed = TRUE
  )
  expect_identical(conditionMessage(e$parent), "too many")
})

test_that("the messages name the id columns taken by default, the optional types, and the rules left", {
  Visits <- new_table_type(
    "PivotVisits",
    columns = list(
      patient_id = type_integer(min = 1L),
      visit = type_character(),
      sbp = type_double(min = 0)
    ),
    rules = list(rule(patient_id >= 1L), rule(sbp < 300))
  )
  v <- Visits(
    patient_id = c(1L, 1L, 2L),
    visit = c("v1", "v2", "v1"),
    sbp = c(120, 125, 130)
  )
  out <- pivot_said(r8pivot(v, "visit", values_from = "sbp"))
  expect_length(out$default, 1L)
  expect_match(
    out$default,
    "The pivot is by `patient_id`, the column outside `names_from` and `values_from`. [pivot_by_default]",
    fixed = TRUE
  )
  expect_match(
    out$default,
    "values_from = \"sbp\", by = \"patient_id\")",
    fixed = TRUE
  )
  expect_length(out$types, 1L)
  expect_match(
    out$types,
    "1 new column stores the optional form of its source's type: a cell that no row gives is missing. [pivot_types]",
    fixed = TRUE
  )
  expect_match(
    out$types,
    "`v2` of `sbp`: double [0, Inf] to double [0, Inf] or NA",
    fixed = TRUE
  )
  expect_length(out$rules, 1L)
  expect_match(out$rules, "Rule 2 dropped", fixed = TRUE)
  expect_length(r8rules(out$value), 1L)
  # With fill, the columns keep their types.
  out <- pivot_said(r8pivot(
    v,
    "visit",
    values_from = "sbp",
    by = "patient_id",
    fill = 0
  ))
  expect_length(out$types, 0L)
  expect_length(out$default, 0L)
  # verbosity 0 silences them.
  expect_silent(r8pivot(v, "visit", values_from = "sbp", verbosity = 0L))
})

test_that("an entry of a count or a sum keeps its stated type where a cell has no row", {
  x <- Raven(
    id = c(1L, 1L, 2L),
    test = c("a", "b", "a"),
    value = c(1, 2, 3)
  )
  out <- pivot_said(r8pivot(
    x,
    "test",
    by = "id",
    aggregates = list(
      n = calc(n(), type = type_integer(min = 0L)),
      top = calc(max(value), type = type_double(min = 0))
    )
  ))
  types <- as.data.frame(r8columns(out$value))
  expect_identical(
    types$type,
    c(
      "integer or NA",
      "integer [0, Inf)",
      "integer [0, Inf)",
      "double [0, Inf]",
      "double [0, Inf] or NA"
    )
  )
  expect_identical(out$value$n_b, c(1L, 0L))
  expect_length(out$types, 1L)
  expect_match(
    out$types,
    "takes its entry's aggregate of no rows, missing for an entry other than a count or a sum. [pivot_types]",
    fixed = TRUE
  )
  expect_match(out$types, "`top_b` of `top`", fixed = TRUE)
})

test_that("a pivot converts and refuses the stated type of an entry as a summary of its cells does", {
  x <- Raven(
    id = c(1L, 1L, 1L, 2L),
    test = c("a", "a", "b", "a"),
    v = c(1, 3, 2, 4),
    w = c(1, 2, 2, 4),
    s = c("lo", "lo", "hi", "hi")
  )
  # The cells of `a` and `b`, with the cell of `id` 2 and `b`, which no row
  # gives, and those of the summary by the id and the names column.
  both <- function(entry, ...) {
    entries <- list(e = entry)
    p <- r8pivot(
      x,
      "test",
      by = "id",
      aggregates = entries,
      verbosity = 0L,
      ...
    )
    expect_no_error(r8validate(p))
    s <- r8summarize(x, entries, by = c("id", "test"), verbosity = 0L)
    expect_identical(p$a, s$e[c(1L, 3L)])
    expect_identical(p$b[1L], s$e[2L])
    p
  }
  expect_identical(both(calc(n(), type = type_double(min = 0)))$b, c(1, 0))
  p <- both(calc(mean(v), type = type_integer()))
  expect_identical(p$a, c(2L, 4L))
  expect_identical(p$b, c(2L, NA))
  # A fraction fills a count that is stored as a double.
  half <- both(calc(n(), type = type_double()), fill = 0.5)
  expect_identical(half$b, c(1, 0.5))
  # A factor from texts, with its missing cell, and `fill` of a level that no
  # cell has; an open factor takes no texts, as in the summary.
  closed <- calc(first(s), type = type_factor(c("lo", "mid", "hi")))
  p <- both(closed)
  expect_identical(levels(p$b), c("lo", "mid", "hi"))
  expect_identical(as.character(p$b), c("hi", NA))
  expect_identical(as.character(both(closed, fill = "mid")$b), c("hi", "mid"))

  # A refusal has the summary's code and words, and names the new column and
  # the row of the wide form where the cell stands, or the whole entry.
  refusal <- function(entry, at) {
    e <- expect_error(
      r8pivot(x, "test", by = "id", aggregates = list(e = entry)),
      class = "r8_error"
    )
    s <- expect_error(
      r8summarize(x, list(e = entry), by = c("id", "test")),
      class = "r8_error"
    )
    expect_identical(class(e), class(s))
    for (text in at) {
      expect_match(conditionMessage(e), text, fixed = TRUE)
    }
  }
  refusal(calc(n(), type = type_date()), "`e` [column_type]")
  refusal(calc(first(s), type = type_factor_open()), "`e` [type_mismatch]")
  refusal(
    calc(mean(w), type = type_integer()),
    "`a`: 1 value at row 1 [not_int"
  )
  refusal(
    calc(first(s), type = type_factor("lo")),
    c("`a`: 1 value at row 2 [not_a", "`b`: 1 value at row 1 [not_a")
  )
  # An exclusive bound refuses an infinite sum.
  refusal(
    calc(sum(v * 1e308), type = type_double(exclusive_max = Inf)),
    "above_max"
  )
  # The aggregate of no rows is checked too, a count of 0 below the bound,
  # and is not computed where the call gives `fill`.
  bound <- calc(n(), type = type_integer(min = 1L))
  expect_error(
    r8pivot(x, "test", by = "id", aggregates = list(e = bound)),
    "`b`: 1 value at row 2 [below_min]",
    fixed = TRUE
  )
  expect_identical(both(bound, fill = 1L)$b, c(1L, 1L))
})

test_that("a pivot by given columns finds them by name in any mark, keeps their facts, and refuses an unknown name of by", {
  yr <- "a\u00f1o"
  d <- data.frame(
    id = c(1L, 1L, 2L),
    y = c(2020L, 2020L, 2021L),
    test = c("a", "b", "a"),
    v = c(1, 2, 3)
  )
  names(d)[2L] <- yr
  x <- r8to_raven(d, verbosity = 0L)
  # `by` names the id column in Latin-1, which the table holds in UTF-8.
  given <- r8pivot(
    x,
    "test",
    values_from = "v",
    by = c("id", iconv(yr, "UTF-8", "latin1"))
  )
  expect_identical(names(given), c("id", yr, "a", "b"))
  expect_identical(given, r8pivot(x, "test", values_from = "v", verbosity = 0L))
  expect_error(
    r8pivot(x, "test", values_from = "v", by = "idd"),
    "`by` names `idd`, which is not a column of `x`",
    class = "r8_error_pivot_column_unknown"
  )
  # A declared id column keeps its unit.
  Visits <- new_table_type(
    "PivotVisits",
    columns = list(
      id = column(type_integer(), unit = "visit"),
      test = type_character(),
      v = type_double()
    )
  )
  w <- r8pivot(
    Visits(id = c(1L, 2L), test = c("a", "b"), v = c(1, 2)),
    "test",
    values_from = "v",
    by = "id",
    verbosity = 0L
  )
  cols <- as.data.frame(r8columns(w))
  expect_identical(cols$unit[cols$name == "id"], "visit")
})

test_that("a new column takes the unit and the description of its value column", {
  Labs <- new_table_type(
    "PivotLabs",
    columns = list(
      patient_id = type_integer(),
      test = type_character(),
      value = column(
        type_double(allow_missing = TRUE),
        unit = "mmol/L",
        description = "The result."
      )
    )
  )
  x <- Labs(
    patient_id = c(1L, 2L),
    test = c("hba1c", "ldl"),
    value = c(6.1, 2.4)
  )
  w <- r8pivot(x, "test", values_from = "value", by = "patient_id")
  cols <- as.data.frame(r8columns(w))
  expect_identical(cols$unit[cols$name == "ldl"], "mmol/L")
  expect_identical(
    cols$description[cols$name == "hba1c"],
    "The result, where `test` is `hba1c`."
  )
})

test_that("the result is the same for any number of threads, with columns of texts beside numbers", {
  skip_on_cran()
  n <- 200000L
  set.seed(185L)
  x <- Raven(
    id = sample.int(n %/% 4L, n, replace = TRUE),
    k = sample(sprintf("k%02d", 1:20), n, replace = TRUE),
    v = stats::rnorm(n),
    t = sample(c("lo", "hi", NA), n, replace = TRUE)
  )
  agg <- calcs(n = n(), mean(v))
  one <- r8pivot(x, "k", by = "id", aggregates = agg, n_threads = 1L)
  four <- r8pivot(x, "k", by = "id", aggregates = agg, n_threads = 4L)
  expect_identical(as.data.frame(one), as.data.frame(four))
  last <- r8pivot(
    x,
    "k",
    by = "id",
    aggregates = calcs(last(t)),
    n_threads = 4L
  )
  expect_identical(nrow(last), length(unique(x$id)))
  # The counts of a summary, spread: the counts of the aggregates.
  y <- r8summarize(x, calcs(n = n()), by = c("id", "k"))
  w <- r8pivot(y, "k", values_from = "n", by = "id", fill = 0L, n_threads = 4L)
  expect_identical(
    unname(as.list(as.data.frame(w))),
    unname(as.list(as.data.frame(one))[1:21])
  )
})

test_that("the setting pivot_max_columns limits the new columns", {
  x <- Raven(id = 1:5, k = letters[1:5], v = 1:5)
  op <- options(r8.pivot_max_columns = 4L)
  on.exit(options(op))
  e <- refuses(r8pivot(x, "k", values_from = "v", by = "id"), "pivot_columns")
  expect_match(conditionMessage(e), "pivot_max_columns", fixed = TRUE)
  options(r8.pivot_max_columns = "many")
  refuses(
    r8pivot(x, "k", values_from = "v", by = "id"),
    "value_problems_option"
  )
  options(r8.pivot_max_columns = NULL)
  expect_identical(
    r8setting(key = "pivot_max_columns", verbosity = 0L),
    100000L
  )
})

test_that("a pivot whose grouping needs more memory than the setting memory_limit is refused before it groups, by the call, its dry run, and its plan", {
  x <- Raven(
    id = rep(1:3, each = 2L),
    test = rep(c("a", "b"), 3L),
    value = as.double(1:6)
  )
  call <- function() {
    r8pivot(x, "test", values_from = "value", by = "id", verbosity = 0L)
  }
  with_opts(list(r8.memory_limit = 100), {
    e <- refuses(call(), "pivot_memory")
    msg <- conditionMessage(e)
    expect_match(
      msg,
      "more than the 100 B that the setting \"memory_limit\" admits.",
      fixed = TRUE
    )
    for (part in c(
      "216 B for the grouping of the rows; the 6 rows of `x`",
      "keep the long form, which holds the same values in 6 rows",
      "group by fewer id columns with `by`",
      "r8setting(key = \"memory_limit\") lists its sources"
    )) {
      expect_match(msg, part, fixed = TRUE)
    }
    refuses(
      r8dry_run(r8pivot(x, "test", values_from = "value", by = "id")),
      "pivot_memory"
    )
    refuses(
      r8explain(r8pivot(x, "test", values_from = "value", by = "id")),
      "pivot_memory"
    )
  })
  # `Inf` leaves the address space as the only bound.
  with_opts(list(r8.memory_limit = Inf), {
    expect_identical(call()$a, c(1, 3, 5))
  })
  # The environment variable states the limit where the option holds none.
  with_opts(list(r8.memory_limit = NULL), {
    with_env(c(R8_MEMORY_LIMIT = "100"), refuses(call(), "pivot_memory"))
    # Under the built-in limit, a need below 64 MiB reads nothing and runs.
    with_env(c(R8_MEMORY_LIMIT = ""), {
      expect_identical(call()$b, c(2, 4, 6))
    })
  })
  with_opts(list(r8.memory_limit = "big"), {
    refuses(call(), "value_problems_option")
  })
})

test_that("a pivot whose wide form needs more memory than the setting memory_limit is refused after it groups, stating the share of cells that its rows fill where the share is under 1%", {
  x <- Raven(
    id = 1:200,
    code = sprintf("c%03d", 1:200),
    value = as.double(1:200)
  )
  # The grouping of 200 rows needs 7,200 B, within the limit; the wide form
  # of 40,000 cells does not fit.
  with_opts(list(r8.memory_limit = 100000), {
    e <- refuses(
      r8pivot(x, "code", values_from = "value", by = "id", verbosity = 0L),
      "pivot_memory"
    )
    refuses(
      r8dry_run(r8pivot(x, "code", values_from = "value", by = "id")),
      "pivot_memory"
    )
    refuses(
      r8explain(r8pivot(x, "code", values_from = "value", by = "id")),
      "pivot_memory"
    )
  })
  msg <- conditionMessage(e)
  for (part in c(
    "more than the 97.7 KiB that the setting \"memory_limit\" admits.",
    "for the new columns",
    "for the id columns",
    "for the placement of the rows",
    "40,000 cells, 200 rows by 200 new columns, of which the 200 rows of `x` fill at most 0.50%",
    "pivot fewer names: `code` holds 200 values"
  )) {
    expect_match(msg, part, fixed = TRUE)
  }
})

test_that("a pivot that needs more than half the limit runs with the message memory_share, printed once in a command", {
  x <- Raven(
    id = rep(1:3, each = 2L),
    test = rep(c("a", "b"), 3L),
    value = as.double(1:6)
  )
  call <- function(verbosity = 1L) {
    r8pivot(
      x,
      "test",
      values_from = "value",
      by = "id",
      n_threads = 2L,
      verbosity = verbosity
    )
  }
  need <- largest_need(function() call(0L))
  with_opts(list(r8.memory_limit = ceiling(1.5 * need)), {
    command_end()
    m <- expect_message(call(), class = "r8_cost")
    expect_s3_class(m, "r8_info_memory_share")
    expect_identical(m[["function_name"]], "R8::pivot")
    expect_match(
      conditionMessage(m),
      "^`r8pivot\\(\\)` allocates about [0-9.]+ B, 6[0-9]% of the [0-9]+ B that the setting \"memory_limit\" states\\. \\[memory_share\\]\n  [0-9]+ B for the grouping of the rows"
    )
    expect_null(command_end())
    out <- printed(
      for (i in 1:3) {
        call()
      }
    )
    expect_length(out, 2L)
    expect_identical(
      command_end(),
      "`r8pivot()` allocated more than half of its memory limit in 2 further calls. [memory_share_repeated]\n"
    )
    expect_silent(call(0L))
    expect_null(command_end())
  })
})

test_that("the dry run of a pivot describes its result without writing a cell", {
  # The binding gives the rows and the rules' positions as R's integers,
  # which the value of `R8::Changes` holds without a conversion.
  d <- expect_silent(r8dry_run(r8pivot(
    labs(),
    "test",
    values_from = "value",
    by = "patient_id"
  )))
  expect_s3_class(d, "R8::Changes")
  expect_identical(d$rows, 5L)
  expect_identical(d$rows_after, 3L)
  ch <- as.data.frame(d$columns)
  expect_identical(
    ch$change,
    c("kept", "names", "spread", "added", "added")
  )
  expect_identical(ch$to, c("patient_id", NA, NA, "hba1c", "ldl"))
  expect_identical(d$pivot$names, c("hba1c", "ldl"))
  expect_identical(d$pivot$cells, 6)
  expect_identical(d$pivot$cells_absent, 1)
  expect_false(d$pivot$by_default)
  # A column that the aggregates read.
  d <- r8dry_run(r8pivot(
    labs(),
    "test",
    by = "patient_id",
    aggregates = calcs(mean(value))
  ))
  expect_identical(as.data.frame(d$columns)$change[3L], "read")
  # A call that the pivot refuses is refused by the dry run.
  refuses(
    r8dry_run(r8pivot(
      labs(),
      "value",
      values_from = "test",
      by = "patient_id"
    )),
    "pivot_names_type"
  )
})

test_that("the plan of a pivot states its stages, and aggregates add aggregate", {
  expect_identical(attr(r8pivot, "r8_body"), "rust")
  p <- r8explain(r8pivot(
    labs(),
    "test",
    values_from = "value",
    by = "patient_id"
  ))
  kinds <- function(p) vapply(p$nodes, `[[`, "", "kind")
  expect_identical(
    kinds(p),
    c(
      "R8::pivot",
      "r8.check",
      "r8.group",
      "r8.place",
      "r8.gather",
      "r8.assemble"
    )
  )
  expect_identical(p$nodes[[1L]]$meta$rows, 5L)
  expect_identical(p$nodes[[1L]]$meta$rows_after, 3L)
  p <- r8explain(r8pivot(
    labs(),
    "test",
    by = "patient_id",
    aggregates = calcs(n = n())
  ))
  expect_identical(kinds(p)[[5L]], "r8.aggregate")
  # The hash covers the call: another separator, another hash.
  hash <- function(sep) {
    r8explain(r8pivot(
      labs(),
      "test",
      by = "patient_id",
      aggregates = calcs(n = n(), mean(value)),
      separator = sep
    ))$nodes[[1L]]$meta$plan_hash
  }
  expect_false(identical(hash("_"), hash(".")))
})

test_that("a benchmark of a pivot records its plan with its times, and a refusal at its stage", {
  b <- r8bench(r8pivot(
    labs(),
    "test",
    by = "patient_id",
    aggregates = calcs(n = n()),
    verbosity = 0L
  ))
  expect_length(b$plans, 1L)
  st <- as.data.frame(b$plans[[1L]])
  expect_true(all(st$status == "completed"))
  expect_identical(st$t_start[-1L], st$t_end[-nrow(st)])
  refused <- r8bench(try(
    r8pivot(labs(), "value", values_from = "test", by = "patient_id"),
    silent = TRUE
  ))
  st <- as.data.frame(refused$plans[[1L]])
  expect_identical(st$stage, c("check", "group", "place", "gather", "assemble"))
  expect_identical(st$status, c("failed", rep("pending", 4L)))
  expect_identical(
    refused$plans[[1L]]$nodes[[2L]]$meta$code,
    "pivot_names_type"
  )
  expect_no_match(
    refused$plans[[1L]]$nodes[[2L]]$meta$message,
    "[",
    fixed = TRUE
  )
  expect_length(
    r8bench(r8dry_run(r8pivot(
      labs(),
      "test",
      values_from = "value",
      by = "patient_id"
    )))$plans,
    0L
  )
})

test_that("stack() and unstack() of a table are refused, naming r8unpivot() and r8pivot()", {
  e <- refuses(stack(labs()), "stack_of_table")
  expect_match(conditionMessage(e), "r8unpivot(", fixed = TRUE)
  e <- refuses(unstack(labs()), "unstack_of_table")
  expect_match(conditionMessage(e), "r8pivot(", fixed = TRUE)
})

scenario(
  "F48",
  "a count of each code for each patient gives 0 where a patient has none",
  situation = "A user builds one column for each diagnosis code from a table of encounters, one row for each code recorded, to give a model the number of times each patient had each code (rtemis's `dt_keybin_reshape()`).",
  risk = "A patient without a code gets a missing value where the count is 0, and a model that drops or imputes missing values treats the absence of a diagnosis as unknown, with no message.",
  result = "r8pivot() with `aggregates = calcs(n())` gives each cell the count of its rows and each cell without rows the count of no rows, 0; the codes of a closed factor give one column for each level, those that no patient has included.",
  code = {
    dx <- Raven(
      ID = c(1L, 1L, 1L, 2L, 3L, 3L),
      Dx = factor(
        c("E11", "I10", "E11", "I10", "N18", "E11"),
        levels = c("E11", "I10", "N18", "J45")
      )
    )
    w <- r8pivot(dx, "Dx", by = "ID", aggregates = calcs(n()))
    expect_identical(names(w), c("ID", "E11", "I10", "N18", "J45"))
    expect_identical(w$E11, c(2L, 0L, 1L))
    expect_identical(w$I10, c(1L, 1L, 0L))
    expect_identical(w$J45, c(0L, 0L, 0L))
  }
)

scenario(
  "F49",
  "a pivot reads back the long form of an unpivot, cell by cell",
  situation = "A user stacks the systolic and diastolic pressures of two visits into one row for each patient and visit, to model them by visit, and spreads the long form back to one row for each patient.",
  risk = "A reshape that pairs a value with another patient's or visit's row, or that names the columns in another order, gives a table that looks right and holds the pressures of other visits.",
  result = "r8unpivot() with a list of groups and r8pivot() with two value columns are inverses: the wide form's columns `sbp_v1`, `sbp_v2`, `dbp_v1`, and `dbp_v2` hold the cells of the original table, in its order.",
  code = {
    visits <- Raven(
      patient_id = 1:3,
      sbp_v1 = c(120, 135, 118),
      sbp_v2 = c(118, NA, 121),
      dbp_v1 = c(80, 85, 78),
      dbp_v2 = c(79, NA, 80)
    )
    long <- r8unpivot(
      visits,
      list(sbp = c("sbp_v1", "sbp_v2"), dbp = c("dbp_v1", "dbp_v2")),
      names_to = "visit",
      labels = c("v1", "v2")
    )
    wide <- r8pivot(
      long,
      "visit",
      values_from = c("sbp", "dbp"),
      by = "patient_id"
    )
    expect_identical(
      names(wide),
      c("patient_id", "sbp_v1", "sbp_v2", "dbp_v1", "dbp_v2")
    )
    expect_identical(as.data.frame(wide), as.data.frame(visits))
  }
)

scenario(
  "F50",
  "the measurements of each window of time reduce to one value, and a window without one is missing",
  situation = "A user reduces each ICU patient's heart rates to the mean of each window after admission, 0-6 h, 6-12 h, and 12-24 h; patients have a varying number of measurements, and some have none in a window.",
  risk = "A reshape that names only the windows present drops the column of a window that no patient of this cohort reached, so the model's features differ between cohorts; a window without a measurement given a 0 reads as a heart rate of 0.",
  result = "With the windows as a closed factor, r8pivot() with `aggregates = calcs(mean(hr))` gives one column for each window, every level, and the mean of no rows, a missing value, where a patient has no measurement.",
  code = {
    windows <- c("0-6h", "6-12h", "12-24h")
    hr <- Raven(
      patient_id = c(1L, 1L, 1L, 2L, 2L),
      window = factor(
        c("0-6h", "0-6h", "6-12h", "0-6h", "6-12h"),
        levels = windows
      ),
      hr = c(88, 92, 85, 110, 104)
    )
    w <- r8pivot(
      hr,
      "window",
      by = "patient_id",
      aggregates = calcs(mean(hr))
    )
    expect_identical(names(w), c("patient_id", windows))
    expect_identical(w$`0-6h`, c(90, 110))
    expect_identical(w$`6-12h`, c(85, 104))
    expect_identical(w$`12-24h`, c(NA_real_, NA_real_))
  }
)

scenario(
  "F51",
  "a pivot of two rows for one cell is refused, suggesting aggregates",
  situation = "A user spreads a table of lab results to one column for each test, expecting one result for each patient and test; a patient had the same test twice on one day.",
  risk = "A pivot that keeps one of the two values, as base R's `reshape()` does with a warning, or counts them, as data.table's `dcast()` does with a message, gives a cell whose value depends on the order of the rows, or a count where the user expects a result.",
  result = "r8pivot() refuses the call, counting the cells that two rows give and naming the first with its rows, and suggests aggregates that state the reduction: the last row, the mean, or the count.",
  code = {
    x <- Raven(
      patient_id = c(1L, 1L, 2L),
      test = c("ldl", "ldl", "ldl"),
      value = c(130, 128, 98)
    )
    e <- refuses(
      r8pivot(x, "test", values_from = "value", by = "patient_id"),
      "pivot_cells_repeated"
    )
    expect_match(conditionMessage(e), "given by rows 1 and 2", fixed = TRUE)
    expect_match(conditionMessage(e), "last(value)", fixed = TRUE)
    w <- r8pivot(
      x,
      "test",
      by = "patient_id",
      aggregates = calcs(last(value))
    )
    expect_identical(w$ldl, c(128, 98))
  }
)

scenario(
  "F66",
  "a pivot whose wide form needs more memory than the machine has available is refused before it allocates",
  situation = "A user pivots a long table of laboratory results, one row for each patient and test, by a column of test codes that holds thousands of distinct values, on a laptop whose memory holds a fraction of the wide form.",
  risk = "The pivot allocates the wide form, the machine swaps or the operating system ends R, and the work of the session is lost without a message.",
  result = "r8pivot() computes the bytes of its result and of its working memory before it allocates them, and refuses a call that needs more than the setting `memory_limit`, by default the memory available at the call; the refusal states the need by part, the share of cells that the rows of `x` fill, the long form as the alternative, and the setting that admits the call. Its dry run and its plan give the same refusal.",
  code = {
    lab <- Raven(
      patient = 1:200,
      code = sprintf("t%03d", 1:200),
      value = as.double(1:200)
    )
    with_opts(list(r8.memory_limit = 100000), {
      e <- expect_error(
        r8pivot(lab, "code", values_from = "value", by = "patient"),
        class = "r8_error_pivot_memory"
      )
      expect_match(conditionMessage(e), "fill at most 0.50%", fixed = TRUE)
      expect_match(
        conditionMessage(e),
        "keep the long form, which holds the same values in 200 rows",
        fixed = TRUE
      )
      expect_error(
        r8dry_run(r8pivot(lab, "code", values_from = "value", by = "patient")),
        class = "r8_error_pivot_memory"
      )
    })
  }
)
