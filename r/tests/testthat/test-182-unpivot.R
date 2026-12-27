# test-182-unpivot.R
# ::R8::
# 2026- EDG rtemis.org

# r8unpivot(): the columns of a table stacked into one column, beside a
# column of their names. The core decides the rows, the columns, the result's
# type, and the rules (`rtemis_r8::table::reshape`); the conformance corpus
# (`conformance/reshape/`) has the semantics of each form of the call and each
# refusal, which R runs below. These tests hold what R adds: the cells of R's
# vectors of each kind, written on the call's threads and on R's thread, the
# forms of `columns`, the result's facts, and the messages of the column types
# and of the rules.

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

visits <- function() {
  Raven(
    patient_id = 1:3,
    sex = factor(c("f", "m", "f")),
    sbp_v1 = c(120, 135, 118),
    sbp_v2 = c(118, NA, 121),
    dbp_v1 = c(80, 85, 78),
    dbp_v2 = c(79, NA, 80)
  )
}

# The value of `expr` and the messages that it raises, by condition class,
# each muffled.
said <- function(expr) {
  out <- list(types = character(), rules = character(), unique = character())
  value <- withCallingHandlers(
    expr,
    r8_info_unique_not_kept = function(m) {
      out$unique <<- c(out$unique, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    r8_types = function(m) {
      out$types <<- c(out$types, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    r8_rules = function(m) {
      out$rules <<- c(out$rules, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  c(list(value = value), out)
}

# A cell of a result or of a case as text: a date-time by its instant, so
# that the forms of RFC 3339 of one instant are one cell; otherwise as
# `cell_text()` gives it.
unpivot_cell <- function(v) {
  if (
    is.character(v) &&
      grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T", v)
  ) {
    t <- as.POSIXct(v, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
    return(format(as.double(t), digits = 17L))
  }
  cell_text(v)
}

# The rows of `long`, a result of `row_order = "row_major"`, sorted stably by
# its names column `names_to`: the result of `row_order = "column_major"`.
by_column <- function(long, names_to = "name") {
  long[order(as.integer(long[[names_to]]), method = "radix"), ]
}

# A table of a column of each kind that R8 stores, two of each kind that a
# test stacks.
kinds <- function() {
  Raven(
    id = c("a", "b", "c"),
    flag = c(TRUE, NA, FALSE),
    day = as.Date("2026-01-05") + 0:2,
    at = as.POSIXct(c(0, 3600, 7200), origin = "1970-01-01", tz = "UTC"),
    n1 = c(1L, NA, 3L),
    n2 = c(4L, 5L, NA),
    d1 = c(1.5, NA, 3.5),
    d2 = c(NaN, 2.5, NA),
    t1 = c("x", NA, "z"),
    t2 = c("u", "v", NA),
    l1 = c(TRUE, NA, NA),
    l2 = c(FALSE, NA, TRUE),
    f1 = factor(c("lo", "hi", NA), levels = c("lo", "hi")),
    f2 = factor(c(NA, "lo", NA), levels = c("lo", "hi"))
  )
}

# The cells of a column of `r8_json_parse()`: a factor of R8's document form,
# `levels` and `codes`, by its labels.
unpivot_cells <- function(col) {
  if (is.list(col) && !is.null(names(col)) && "codes" %in% names(col)) {
    levels <- unlist(col[["levels"]])
    return(vapply(
      col[["codes"]],
      function(k) if (is.null(k)) NA_character_ else levels[[k]],
      ""
    ))
  }
  vapply(col, unpivot_cell, "")
}

test_that("R unpivots the tables of the corpus as the crate unpivots them", {
  dir <- corpus_dir("reshape")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suite <- corpus_suites(dir)[["unpivot.json"]]
  ns <- suite[["ir"]][["namespace"]]
  for (t in suite[["ir"]][["types"]]) {
    expect_null(r8_declare_type(t, ns, paste0(ns, "::", t[["name"]])))
  }
  versions <- list()
  for (t in suite[["ir"]][["types"]]) {
    versions[[paste0(ns, "::", t[["name"]])]] <- t[["version"]]
  }
  # The case's table as a document of its type.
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
  report <- corpus_report("unpivot", "unpivot")
  op <- options(r8.memory_limit = NULL)
  on.exit(options(op))
  report$run(
    for (case in suite[["cases"]]) {
      report$start("reshape/unpivot.json", case)
      id <- case[["id"]]
      o <- case[["options"]]
      # The case's setting `memory_limit`, unset where the case states none.
      options(r8.memory_limit = o[["memory_limit"]])
      x <- value_of(case[["input"]], case[["type"]])
      columns <- if (is.null(o[["groups"]])) {
        strings(o[["columns"]])
      } else {
        stats::setNames(
          lapply(o[["groups"]], function(g) strings(g[["columns"]])),
          vapply(o[["groups"]], `[[`, "", "name")
        )
      }
      call <- function(verbosity) {
        r8unpivot(
          x,
          columns,
          names_to = o[["names_to"]] %||% "name",
          values_to = o[["values_to"]],
          labels = strings(o[["labels"]]),
          drop_missing = isTRUE(o[["drop_missing"]]),
          row_order = o[["row_order"]] %||% "row_major",
          n_threads = 2L,
          verbosity = verbosity
        )
      }
      dry_run <- function(verbosity = 0L) {
        r8dry_run(r8unpivot(
          x,
          columns,
          names_to = o[["names_to"]] %||% "name",
          values_to = o[["values_to"]],
          labels = strings(o[["labels"]]),
          drop_missing = isTRUE(o[["drop_missing"]]),
          row_order = o[["row_order"]] %||% "row_major",
          n_threads = 2L,
          verbosity = verbosity
        ))
      }
      explain <- function(verbosity = 0L) {
        r8explain(r8unpivot(
          x,
          columns,
          names_to = o[["names_to"]] %||% "name",
          values_to = o[["values_to"]],
          labels = strings(o[["labels"]]),
          drop_missing = isTRUE(o[["drop_missing"]]),
          row_order = o[["row_order"]] %||% "row_major",
          n_threads = 2L,
          verbosity = verbosity
        ))
      }
      expect <- case[["expect"]]
      if (!is.null(expect[["refused"]])) {
        for (run in list(call, dry_run, explain)) {
          e <- tryCatch(run(0L), error = identity)
          expect_true(
            inherits(e, paste0("r8_error_", expect[["refused"]])),
            info = paste(id, conditionMessage(e))
          )
        }
        ran <- ran + 1L
        next
      }
      # The dry run gives the rows of the result and, where the case states
      # it, the description of the result.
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
        expect_identical(d$unpivot$levels, strings(dw[["levels"]]), info = id)
        r <- as.data.frame(d$unpivot$rules)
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
      # The plan, where the case states it: its stages, its headline, its
      # flowchart, and its hash, which covers the table's declaration.
      pw <- expect[["plan"]]
      if (!is.null(pw)) {
        plan <- explain()
        expect_identical(plan$headline, pw[["headline"]], info = id)
        expect_identical(format(plan, "mermaid"), pw[["mermaid"]], info = id)
        kinds <- function(nodes) vapply(nodes, `[[`, "", "kind")
        labels <- function(nodes) vapply(nodes, `[[`, "", "label")
        nodes <- pw[["plan"]][["nodes"]]
        expect_identical(kinds(plan$nodes), kinds(nodes), info = id)
        expect_identical(labels(plan$nodes), labels(nodes), info = id)
        expect_identical(
          plan$nodes[[1L]]$meta$plan_hash,
          nodes[[1L]][["meta"]][["plan_hash"]],
          info = id
        )
      }
      run <- said(call(1L))
      out <- corpus_document(run$value)
      want <- expect[["columns"]]
      expect_identical(
        names(out)[!startsWith(names(out), "$")],
        names(want),
        info = id
      )
      for (k in names(want)) {
        expect_identical(
          unpivot_cells(out[[k]]),
          vapply(want[[k]], unpivot_cell, ""),
          info = paste(id, k)
        )
      }
      for (k in names(expect[["levels"]])) {
        expect_identical(
          levels(run$value[[k]]),
          strings(expect[["levels"]][[k]]),
          info = paste(id, "levels", k)
        )
      }
      types <- expect[["types"]]
      if (!is.null(types)) {
        cols <- r8columns(run$value)
        expect_identical(
          stats::setNames(cols[["type"]], cols[["name"]])[names(types)],
          r_types(unlist(types)),
          info = paste(id, "types")
        )
      }
      # The message of the unique columns of `x`, apart from that of the types.
      dropped <- strings(expect[["unique_not_kept"]])
      expect_length(run$unique, as.integer(length(dropped) > 0L))
      for (k in dropped) {
        expect_match(run$unique, sprintf("`%s`", k), fixed = TRUE, info = id)
      }
      expect_false(any(r8columns(run$value)$unique), info = id)
      widened <- expect[["widened"]]
      if (!is.null(widened)) {
        expect_length(run$types, as.integer(length(widened) > 0L))
        for (w in widened) {
          expect_match(
            run$types,
            sprintf("`%s` in `%s`", w[[1L]], w[[2L]]),
            fixed = TRUE,
            info = id
          )
        }
      }
      rules <- expect[["rules"]]
      if (!is.null(rules)) {
        expect_length(r8rules(run$value), rules[["kept"]])
        expect_length(run$rules, as.integer(length(rules[["dropped"]]) > 0L))
      }
      ran <- ran + 1L
    }
  )
  report$close()
  expect_identical(ran, length(suite[["cases"]]))
})

test_that("r8unpivot() gives each row's stacked rows together, in the order of columns", {
  v <- visits()
  out <- r8unpivot(
    v,
    c("sbp_v1", "sbp_v2"),
    names_to = "visit",
    values_to = "sbp",
    verbosity = 0L
  )
  expect_s3_class(out, "R8::Raven")
  expect_identical(
    names(out),
    c("patient_id", "sex", "dbp_v1", "dbp_v2", "visit", "sbp")
  )
  expect_identical(out$patient_id, rep(1:3, each = 2L))
  expect_identical(out$sex, factor(rep(c("f", "m", "f"), each = 2L)))
  expect_identical(
    out$visit,
    factor(rep(c("sbp_v1", "sbp_v2"), 3L), levels = c("sbp_v1", "sbp_v2"))
  )
  expect_identical(out$sbp, c(120, 118, 135, NA, 118, 121))
  # `values_to` gives `value` by default, and `labels` the levels.
  out <- r8unpivot(v, c("sbp_v1", "sbp_v2"), labels = c("v1", "v2"))
  expect_identical(levels(out$name), c("v1", "v2"))
  expect_identical(out$value, c(120, 118, 135, NA, 118, 121))
})

test_that("a list of groups gives one value column for each entry, one row for each visit", {
  v <- visits()
  out <- r8unpivot(
    v,
    list(sbp = c("sbp_v1", "sbp_v2"), dbp = c("dbp_v1", "dbp_v2")),
    names_to = "visit",
    labels = c("v1", "v2")
  )
  expect_identical(names(out), c("patient_id", "sex", "visit", "sbp", "dbp"))
  expect_identical(as.character(out$visit), rep(c("v1", "v2"), 3L))
  expect_identical(out$sbp, c(120, 118, 135, NA, 118, 121))
  expect_identical(out$dbp, c(80, 79, 85, NA, 78, 80))
  # drop_missing drops the row whose every value is missing.
  out <- r8unpivot(
    v,
    list(sbp = c("sbp_v1", "sbp_v2"), dbp = c("dbp_v1", "dbp_v2")),
    names_to = "visit",
    labels = c("v1", "v2"),
    drop_missing = TRUE
  )
  expect_identical(out$patient_id, c(1L, 1L, 2L, 3L, 3L))
  expect_identical(as.character(out$visit), c("v1", "v2", "v1", "v1", "v2"))
  # The entries of a list are names or each().
  by_each <- r8unpivot(
    v,
    list(sbp = each(starts_with = "sbp_"), dbp = c("dbp_v1", "dbp_v2")),
    names_to = "visit",
    labels = c("v1", "v2"),
    drop_missing = TRUE
  )
  expect_identical(r8to_data_frame(by_each), r8to_data_frame(out))
  refuses(
    r8unpivot(
      v,
      list(sbp = c("sbp_v1", "sbp_v2"), dbp = c("dbp_v1", "dbp_v2"))
    ),
    "unpivot_labels_required"
  )
  # An empty label is a level that prints as nothing, and that a pivot of the
  # long form refuses as a column name.
  e <- refuses(
    r8unpivot(v, c("sbp_v1", "sbp_v2"), labels = c("", "v2")),
    "unpivot_label_empty"
  )
  expect_identical(e$received$at, 1L)
  refuses(
    r8dry_run(r8unpivot(v, c("sbp_v1", "sbp_v2"), labels = c("v1", ""))),
    "unpivot_label_empty"
  )
})

test_that("integers stacked with doubles suggest the conversion of the integers to the doubles' type, whatever their order", {
  for (x in list(
    Raven(id = 1:2, a = c(1L, 2L), b = c(1.5, 2.5)),
    Raven(id = 1:2, b = c(1.5, 2.5), a = c(1L, 2L))
  )) {
    e <- refuses(r8unpivot(x, setdiff(names(x), "id")), "unpivot_kinds")
    expect_match(
      conditionMessage(e),
      "r8to_raven(x, types = list(a = type_double(",
      fixed = TRUE
    )
  }
})

test_that("columns takes names, an each(), or a named list, and refuses another value", {
  v <- visits()
  by_name <- r8unpivot(v, c("dbp_v1", "dbp_v2"))
  expect_identical(
    r8to_data_frame(r8unpivot(v, each(starts_with = "dbp_"))),
    r8to_data_frame(by_name)
  )
  expect_identical(
    r8to_data_frame(r8unpivot(v, each("dbp_v1", "dbp_v2"))),
    r8to_data_frame(by_name)
  )
  e <- refuses(r8unpivot(v, 5:6), "value_problems_argument")
  expect_match(conditionMessage(e), "names(v)[5:6]", fixed = TRUE)
  # The positions as R code, in the suggestion of the names at them.
  e <- refuses(r8unpivot(v, c(1, 3)), "value_problems_argument")
  expect_match(conditionMessage(e), "names(v)[c(1, 3)]", fixed = TRUE)
  e <- refuses(r8unpivot(v, c(4L, 2L)), "value_problems_argument")
  expect_match(conditionMessage(e), "names(v)[c(4L, 2L)]", fixed = TRUE)
  e <- refuses(r8unpivot(v, 2), "value_problems_argument")
  expect_match(conditionMessage(e), "names(v)[2]", fixed = TRUE)
  refuses(r8unpivot(v, c("dbp_v1", NA)), "value_problems_argument")
  refuses(r8unpivot(v, list(c("dbp_v1", "dbp_v2"))), "value_problems_argument")
  refuses(r8unpivot(v, list(dbp = 1:2)), "value_problems_argument")
  refuses(r8unpivot(v, each(starts_with = "pulse")), "selection_problems")
  refuses(r8unpivot(v, character()), "unpivot_columns_empty")
  refuses(r8unpivot(v, c("dbp_v1", "dbp_v3")), "unpivot_column_unknown")
  refuses(r8unpivot(v, "dbp_v1", "visit"), "call_arguments_unmatched")
  # A column name written without quotes is refused with the names as strings;
  # the hint reads the promise's expression, API from R 4.6.
  if (getRversion() >= "4.6.0") {
    e <- refuses(r8unpivot(v, c(dbp_v1, dbp_v2)), "index_reads_column")
    expect_match(conditionMessage(e), 'c("dbp_v1", "dbp_v2")', fixed = TRUE)
  }
})

test_that("an option of the threads outside its type is refused at the call", {
  v <- visits()
  stacked <- c("sbp_v1", "sbp_v2")
  with_opts(list(r8.n_threads = "two"), {
    e <- refuses(r8unpivot(v, stacked), "value_problems_option")
    expect_match(conditionMessage(e), "`r8.n_threads`", fixed = TRUE)
    # The argument comes before the option.
    expect_identical(nrow(r8unpivot(v, stacked, n_threads = 1L)), 6L)
  })
  with_opts(list(r8.math = "fast"), {
    e <- refuses(r8unpivot(v, stacked), "value_problems_option")
    expect_match(conditionMessage(e), "`r8.math`", fixed = TRUE)
  })
  # The plan and the dry run read the threads as the call does.
  with_opts(list(r8.n_threads = 0L), {
    refuses(r8explain(r8unpivot(v, stacked)), "value_problems_option")
    refuses(r8dry_run(r8unpivot(v, stacked)), "value_problems_option")
  })
})

test_that("the cells of each kind of column are written in the long form's order", {
  x <- kinds()
  long <- function(columns, ...) {
    r8unpivot(x, columns, ..., n_threads = 2L, verbosity = 0L)
  }
  out <- long(c("n1", "n2"))
  expect_identical(out$id, rep(c("a", "b", "c"), each = 2L))
  expect_identical(out$flag, rep(c(TRUE, NA, FALSE), each = 2L))
  expect_identical(out$day, rep(as.Date("2026-01-05") + 0:2, each = 2L))
  expect_identical(attr(out$at, "tzone"), "UTC")
  expect_identical(as.double(out$at), rep(c(0, 3600, 7200), each = 2L))
  expect_identical(out$value, c(1L, 4L, NA, 5L, 3L, NA))
  expect_identical(long(c("t1", "t2"))$value, c("x", "u", NA, "v", "z", NA))
  expect_identical(long(c("l1", "l2"))$value, c(TRUE, FALSE, NA, NA, NA, TRUE))
  expect_identical(
    long(c("f1", "f2"))$value,
    factor(c("lo", NA, "hi", "lo", NA, NA), levels = c("lo", "hi"))
  )
  # drop_missing, through the kernels of numbers and the walk of other kinds.
  kept <- long(c("n1", "n2"), drop_missing = TRUE)
  expect_identical(kept$id, c("a", "a", "b", "c"))
  expect_identical(kept$value, c(1L, 4L, 5L, 3L))
  kept <- long(c("t1", "t2"), drop_missing = TRUE)
  expect_identical(kept$id, c("a", "a", "b", "c"))
  expect_identical(as.character(kept$name), c("t1", "t2", "t2", "t1"))
  expect_identical(kept$value, c("x", "u", "v", "z"))
  kept <- long(c("l1", "l2"), drop_missing = TRUE)
  expect_identical(kept$value, c(TRUE, FALSE, TRUE))
  kept <- long(c("f1", "f2"), drop_missing = TRUE)
  expect_identical(kept$id, c("a", "b", "b"))
  expect_identical(
    kept$value,
    factor(c("lo", "hi", "lo"), levels = c("lo", "hi"))
  )
})

test_that("a column that R holds in no array, a compact sequence or a deferred conversion to texts, is read and stays as it is", {
  n <- 3000L
  x <- Raven(
    id = seq_len(n),
    site = as.character(seq_len(n)),
    a = as.double(seq_len(n)),
    b = -as.double(seq_len(n))
  )
  # The table holds the vectors given.
  held <- unclass(x)
  expect_true(is_compact(held$id))
  expect_true(is_compact(held$site))
  for (order in c("row_major", "column_major")) {
    out <- r8unpivot(x, c("a", "b"), row_order = order, verbosity = 0L)
    each <- if (order == "row_major") 2L else 1L
    times <- if (order == "row_major") 1L else 2L
    expect_identical(out$id, rep(seq_len(n), times = times, each = each))
    expect_identical(
      out$site,
      rep(as.character(seq_len(n)), times = times, each = each)
    )
  }
  expect_true(is_compact(held$id))
})

test_that("dates given as integers are stored as doubles at construction, so that their unpivot is one value column of dates", {
  x <- converted(Raven(
    id = 1:2,
    d1 = structure(c(20000L, 20001L), class = "Date"),
    d2 = as.Date(c("2026-01-05", NA))
  ))
  out <- r8unpivot(x, c("d1", "d2"), verbosity = 0L)
  expect_identical(
    out$value,
    as.Date(c(20000, 20458, 20001, NA))
  )
})

test_that("row_order = \"column_major\" gives the rows of each stacked column together: the rows of row_major, sorted stably by the names column", {
  x <- kinds()
  # Every kind of value column and of repeated column, at both values of
  # drop_missing, on one thread and on two.
  for (columns in list(
    c("n1", "n2"),
    c("d1", "d2"),
    c("t1", "t2"),
    c("l1", "l2"),
    c("f1", "f2"),
    "d1"
  )) {
    for (drop in c(FALSE, TRUE)) {
      for (threads in 1:2) {
        long <- function(order) {
          r8unpivot(
            x,
            columns,
            drop_missing = drop,
            row_order = order,
            n_threads = threads,
            verbosity = 0L
          )
        }
        info <- paste(c(columns, drop, threads), collapse = " ")
        expect_identical(
          long("column_major"),
          by_column(long("row_major")),
          info = info
        )
      }
    }
  }
  out <- r8unpivot(x, c("n1", "n2"), row_order = "column_major", verbosity = 0L)
  expect_identical(out$id, rep(c("a", "b", "c"), 2L))
  expect_identical(out$value, c(1L, NA, 3L, 4L, 5L, NA))
  expect_identical(
    out$name,
    factor(rep(c("n1", "n2"), each = 3L), levels = c("n1", "n2"))
  )
  # With groups, the i-th column of every group shares its rows.
  groups <- list(n = c("n1", "n2"), d = c("d1", "d2"))
  for (drop in c(FALSE, TRUE)) {
    long <- function(order) {
      r8unpivot(
        x,
        groups,
        names_to = "visit",
        labels = c("v1", "v2"),
        drop_missing = drop,
        row_order = order,
        verbosity = 0L
      )
    }
    expect_identical(
      long("column_major"),
      by_column(long("row_major"), "visit"),
      info = paste("groups", drop)
    )
  }
  # Open factors whose levels the value column combines.
  open <- r8to_raven(
    x[c("id", "f1", "f2")],
    types = list(
      f1 = type_factor_open(na = TRUE),
      f2 = type_factor_open(na = TRUE)
    ),
    verbosity = 0L
  )
  expect_identical(
    r8unpivot(open, c("f1", "f2"), row_order = "column_major"),
    by_column(r8unpivot(open, c("f1", "f2")))
  )
  # Each count of stacked columns from 1 to 17.
  wide <- do.call(
    Raven,
    c(
      list(id = 1:5),
      stats::setNames(
        lapply(1:17, function(j) {
          replace(as.double(1:5 + 10L * j), j %% 5L + 1L, NA)
        }),
        paste0("w", 1:17)
      )
    )
  )
  for (k in 1:17) {
    for (drop in c(FALSE, TRUE)) {
      long <- function(order) {
        r8unpivot(
          wide,
          paste0("w", seq_len(k)),
          drop_missing = drop,
          row_order = order,
          verbosity = 0L
        )
      }
      expect_identical(
        long("column_major"),
        by_column(long("row_major")),
        info = paste(k, drop)
      )
    }
  }
  # A table of no row.
  empty <- r8unpivot(x[integer(), ], c("n1", "n2"), row_order = "column_major")
  expect_identical(nrow(empty), 0L)
  refuses(
    r8unpivot(x, c("n1", "n2"), row_order = "by_column"),
    "value_problems_argument"
  )
})

test_that("open factors take their levels combined, in the order of the columns", {
  x <- r8to_raven(
    Raven(
      id = 1:2,
      f = factor(c("b", "a"), levels = c("b", "a")),
      g = factor(c("c", NA), levels = c("c", "a"))
    ),
    types = list(
      f = type_factor_open(),
      g = type_factor_open(na = TRUE)
    ),
    verbosity = 0L
  )
  out <- r8unpivot(x, c("f", "g"), drop_missing = TRUE)
  expect_identical(levels(out$value), c("b", "a", "c"))
  expect_identical(as.character(out$value), c("b", "c", "a"))
  expect_identical(out$id, c(1L, 1L, 2L))
})

test_that("the value column takes the facts that its stacked columns share", {
  Visits <- new_table_type(
    "UnpivotVisits",
    columns = list(
      patient_id = column(type_integer(min = 1L), unique = TRUE),
      sbp_v1 = column(
        type_double(min = 0, max = 300, na = TRUE),
        unit = "mm[Hg]",
        description = "Systolic blood pressure."
      ),
      sbp_v2 = column(
        type_double(min = 0, max = 300, na = TRUE),
        unit = "mm[Hg]",
        description = "Systolic blood pressure."
      ),
      sbp_v3 = column(
        type_double(min = 50, max = 250, na = TRUE),
        unit = "mm[Hg]",
        description = "Systolic blood pressure at the third visit."
      )
    ),
    rules = list(rule(sbp_v1 >= 0))
  )
  v <- Visits(
    patient_id = 1:2,
    sbp_v1 = c(120, 135),
    sbp_v2 = c(118, NA),
    sbp_v3 = c(NA, 140)
  )
  run <- said(r8unpivot(v, c("sbp_v1", "sbp_v2"), values_to = "sbp"))
  facts <- r8columns(run$value)
  expect_identical(facts$name, c("patient_id", "sbp_v3", "name", "sbp"))
  expect_identical(facts$unit, c(NA, "mm[Hg]", NA, "mm[Hg]"))
  expect_identical(
    facts$description,
    c(
      NA,
      "Systolic blood pressure at the third visit.",
      NA,
      "Systolic blood pressure."
    )
  )
  # The result marks no column `unique`, with a message, and the value column keeps
  # the type.
  expect_false(any(facts$unique))
  expect_length(run$unique, 1L)
  expect_identical(
    facts$type,
    c(
      "integer [1, Inf)",
      "double [50, 250] or NA",
      "factor {\"sbp_v1\", \"sbp_v2\"}",
      "double [0, 300] or NA"
    )
  )
  expect_length(run$types, 0L)
  # The rule reads a stacked column: the result leaves it, with a message.
  expect_length(r8rules(run$value), 0L)
  expect_length(run$rules, 1L)
  # A third column of other bounds and another description widens the type,
  # with a message, and the value column takes no description.
  run <- said(r8unpivot(v, c("sbp_v1", "sbp_v2", "sbp_v3")))
  facts <- r8columns(run$value)
  expect_identical(facts$description[[3L]], NA_character_)
  expect_identical(facts$type[[3L]], "double [0, 300] or NA")
  expect_length(run$types, 1L)
  expect_match(
    run$types,
    "`sbp_v3` in `value`: double [50, 250] or NA to double [0, 300] or NA",
    fixed = TRUE
  )
  # drop_missing stores the form of the type that admits no missing cell.
  run <- said(r8unpivot(v, c("sbp_v1", "sbp_v2"), drop_missing = TRUE))
  expect_identical(
    r8columns(run$value)$type[[4L]],
    "double [0, 300]"
  )
})

test_that("the messages of an unpivot print under their throttle, and verbosity 0 silences them", {
  x <- r8to_raven(
    Raven(id = 1:2, a = c(1, 2), b = c(3, 4)),
    types = list(a = type_double(min = 0), b = type_double(min = 1)),
    verbosity = 0L
  )
  command_end()
  m <- expect_message(r8unpivot(x, c("a", "b")), class = "r8_types")
  expect_s3_class(m, "r8_info_unpivot_types")
  expect_identical(m[["function_name"]], "R8::unpivot")
  expect_null(command_end())
  out <- printed(
    for (i in 1:3) {
      r8unpivot(x, c("a", "b"))
    }
  )
  expect_length(out, 2L)
  expect_identical(
    command_end(),
    "Column types changed in 2 further calls of `r8unpivot()`. [types_repeated]\n"
  )
  expect_silent(r8unpivot(x, c("a", "b"), verbosity = 0L))
  expect_silent(r8unpivot(x, c("b", "a")[1L]))
  expect_null(command_end())
})

test_that("the result is the same for any number of threads, with columns of texts beside numbers", {
  skip_on_cran()
  n <- 200000L
  set.seed(2026L)
  x <- Raven(
    id = sprintf("p%06d", seq_len(n)),
    age = as.double(sample(18:90, n, replace = TRUE)),
    w1 = ifelse(stats::runif(n) < 0.2, NA, stats::rnorm(n, 70, 10)),
    w2 = ifelse(stats::runif(n) < 0.2, NA, stats::rnorm(n, 70, 10)),
    w3 = ifelse(stats::runif(n) < 0.2, NA, stats::rnorm(n, 70, 10))
  )
  for (drop in c(FALSE, TRUE)) {
    one <- r8unpivot(
      x,
      c("w1", "w2", "w3"),
      drop_missing = drop,
      n_threads = 1L,
      verbosity = 0L
    )
    two <- r8unpivot(
      x,
      c("w1", "w2", "w3"),
      drop_missing = drop,
      n_threads = 2L,
      verbosity = 0L
    )
    expect_identical(r8to_data_frame(two), r8to_data_frame(one))
    by_columns <- lapply(1:2, function(threads) {
      r8unpivot(
        x,
        c("w1", "w2", "w3"),
        drop_missing = drop,
        row_order = "column_major",
        n_threads = threads,
        verbosity = 0L
      )
    })
    expect_identical(by_columns[[2L]], by_columns[[1L]])
    expect_identical(by_columns[[1L]], by_column(one))
    rows <- if (drop) {
      which(!is.na(t(as.matrix(as.data.frame(x)[c("w1", "w2", "w3")]))))
    } else {
      seq_len(3L * n)
    }
    expect_identical(one$id, rep(x$id, each = 3L)[rows])
    expect_identical(
      one$value,
      as.vector(t(as.matrix(as.data.frame(x)[c("w1", "w2", "w3")])))[rows]
    )
  }
})

test_that("rtemis's tuner gives its metrics in long form, one row for each metric", {
  tuning <- Raven(
    alpha = c(0, 0.5, 1),
    lambda = c(0.01, 0.01, 0.1),
    auc = c(0.81, 0.84, 0.79),
    brier = c(0.12, 0.11, 0.13)
  )
  out <- r8unpivot(tuning, c("auc", "brier"), names_to = "metric")
  expect_identical(names(out), c("alpha", "lambda", "metric", "value"))
  expect_identical(out$alpha, rep(c(0, 0.5, 1), each = 2L))
  expect_identical(levels(out$metric), c("auc", "brier"))
  expect_identical(out$value, c(0.81, 0.12, 0.84, 0.11, 0.79, 0.13))
})

test_that("an unpivot that needs more memory than the setting memory_limit is refused by the call, its dry run, and its plan", {
  x <- Raven(id = 1:3, w1 = c(1, 2, 3), w2 = c(4, 5, 6))
  call <- function() r8unpivot(x, c("w1", "w2"), verbosity = 0L)
  with_opts(list(r8.memory_limit = 50), {
    e <- refuses(call(), "unpivot_memory")
    msg <- conditionMessage(e)
    expect_match(
      msg,
      "The unpivot needs about [0-9]+ B of memory, more than the 50 B that the setting \"memory_limit\" admits\\."
    )
    expect_match(
      msg,
      "6 rows of the long form from the 3 rows of `x`",
      fixed = TRUE
    )
    refuses(r8dry_run(r8unpivot(x, c("w1", "w2"))), "unpivot_memory")
    refuses(r8explain(r8unpivot(x, c("w1", "w2"))), "unpivot_memory")
  })
  with_opts(list(r8.memory_limit = Inf), {
    expect_identical(call()$value, c(1, 4, 2, 5, 3, 6))
  })
})

test_that("an unpivot that needs more than half the limit runs with the message memory_share, which verbosity 0 silences", {
  x <- Raven(id = 1:3, w1 = c(1, 2, 3), w2 = c(4, 5, 6))
  call <- function(verbosity = 1L) {
    r8unpivot(x, c("w1", "w2"), n_threads = 2L, verbosity = verbosity)
  }
  with_opts(list(r8.memory_limit = ceiling(1.5 * need_of(call))), {
    m <- expect_message(call(), class = "r8_cost")
    expect_s3_class(m, "r8_info_memory_share")
    expect_identical(m[["function_name"]], "R8::unpivot")
    expect_match(
      conditionMessage(m),
      "`r8unpivot()` allocates about",
      fixed = TRUE
    )
    expect_silent(call(0L))
    expect_null(command_end())
  })
})

test_that("the dry run of an unpivot describes its result without writing a cell", {
  v <- visits()
  d <- expect_silent(r8dry_run(r8unpivot(
    v,
    list(sbp = c("sbp_v1", "sbp_v2"), dbp = each(starts_with = "dbp_")),
    names_to = "visit",
    labels = c("v1", "v2"),
    drop_missing = TRUE
  )))
  expect_identical(c(d$rows, d$rows_after), c(3L, 5L))
  ch <- as.data.frame(d$columns)
  expect_identical(
    ch$change,
    c("kept", "kept", rep("stacked", 4L), rep("added", 3L))
  )
  expect_identical(ch$to[3:6], c("sbp", "sbp", "dbp", "dbp"))
  expect_identical(ch$table, c(rep("x", 6L), rep(NA, 3L)))
  expect_identical(d$unpivot$levels, c("v1", "v2"))
  # The order of rows changes no part of the description but the call.
  by_columns <- r8dry_run(r8unpivot(
    v,
    list(sbp = c("sbp_v1", "sbp_v2"), dbp = each(starts_with = "dbp_")),
    names_to = "visit",
    labels = c("v1", "v2"),
    drop_missing = TRUE,
    row_order = "column_major"
  ))
  by_columns$call <- d$call
  expect_identical(by_columns, d)
  # The each() of the second entry, with the columns that it selects.
  s <- as.data.frame(d$selections)
  expect_identical(unique(s$entry), 2L)
  expect_identical(s$column[s$selected], c("dbp_v1", "dbp_v2"))
  # The rows after are those of the unpivot.
  expect_identical(
    nrow(r8unpivot(
      v,
      list(sbp = c("sbp_v1", "sbp_v2"), dbp = c("dbp_v1", "dbp_v2")),
      labels = c("v1", "v2"),
      drop_missing = TRUE
    )),
    5L
  )
  # A rule that reads a stacked column is left, and the dry run says so in
  # its value alone.
  r <- r8to_raven(
    v,
    rules = list(rule(sbp_v1 > 50, id = "SBP_FLOOR"), rule(patient_id > 0L))
  )
  d <- expect_silent(r8dry_run(r8unpivot(r, c("sbp_v1", "sbp_v2"))))
  expect_identical(
    as.data.frame(d$unpivot$rules)[c("id", "kept")],
    data.frame(id = c("SBP_FLOOR", NA), kept = c(FALSE, TRUE))
  )
  refuses(
    r8dry_run(r8unpivot(v, c("sbp_v1", "sex"))),
    "unpivot_kinds"
  )
  # The body of r8unpivot() holds no test of a dry run or of a plan: the two
  # call its companions.
  expect_false(any(grepl("dry_running|explaining", deparse(body(r8unpivot)))))
})

test_that("the plan of an unpivot states its stages, and drop_missing adds keep", {
  v <- visits()
  p <- r8explain(r8unpivot(v, c("sbp_v1", "sbp_v2"), verbosity = 0L))
  kinds <- vapply(p$nodes, `[[`, "", "kind")
  expect_identical(
    kinds,
    c("R8::unpivot", "r8.check", "r8.unify", "r8.gather", "r8.assemble")
  )
  expect_identical(
    p$headline,
    "r8unpivot(): unpivot of 2 columns, 3 rows, 6 rows after, in Rust"
  )
  kept <- r8explain(r8unpivot(v, c("sbp_v1", "sbp_v2"), drop_missing = TRUE))
  expect_identical(kept$nodes[[4L]]$kind, "r8.keep")
  expect_identical(kept$nodes[[1L]]$meta$rows_after, 5L)
  # The hash covers the arguments.
  expect_false(identical(
    p$nodes[[1L]]$meta$plan_hash,
    kept$nodes[[1L]]$meta$plan_hash
  ))
  # The stage gather names the order of rows, which the hash covers.
  by_columns <- r8explain(r8unpivot(
    v,
    c("sbp_v1", "sbp_v2"),
    row_order = "column_major"
  ))
  expect_identical(p$nodes[[4L]]$label, "row_major")
  expect_identical(by_columns$nodes[[4L]]$label, "column_major")
  expect_false(identical(
    p$nodes[[1L]]$meta$plan_hash,
    by_columns$nodes[[1L]]$meta$plan_hash
  ))
  refuses(
    r8explain(r8unpivot(v, c("sbp_v1", "nope"))),
    "unpivot_column_unknown"
  )
})

test_that("a benchmark of an unpivot records its plan with its times, and a refusal at its stage", {
  v <- visits()
  b <- r8bench(r8unpivot(
    v,
    c("sbp_v1", "sbp_v2"),
    drop_missing = TRUE,
    verbosity = 0L
  ))
  expect_length(b$plans, 1L)
  st <- as.data.frame(b$plans[[1L]])
  expect_true(all(st$status == "completed"))
  expect_identical(st$t_start[-1L], st$t_end[-nrow(st)])
  # The plan of a run is the plan of the call, with its times.
  bare <- function(plan) {
    lapply(plan$nodes, function(n) {
      n[c("status", "t_start", "t_end")] <- NULL
      n$meta[c("busy", "call", "r8_version", "platform")] <- NULL
      n
    })
  }
  expect_identical(
    bare(b$plans[[1L]]),
    bare(r8explain(r8unpivot(
      v,
      c("sbp_v1", "sbp_v2"),
      drop_missing = TRUE,
      verbosity = 0L
    )))
  )
  refused <- r8bench(try(r8unpivot(v, c("sbp_v1", "sex")), silent = TRUE))
  st <- as.data.frame(refused$plans[[1L]])
  expect_identical(st$status, c("completed", "failed", "pending", "pending"))
  # The failed stage holds the refusal's code beside its headline.
  failed <- refused$plans[[1L]]$nodes[[3L]]$meta
  expect_identical(failed$code, "unpivot_kinds")
  expect_identical(failed$message, "The stacked columns are of 2 kinds.")
  # A dry run and a plan record none.
  expect_length(
    r8bench(r8dry_run(r8unpivot(v, c("sbp_v1", "sbp_v2"))))$plans,
    0L
  )
  expect_length(
    r8bench(r8explain(r8unpivot(v, c("sbp_v1", "sbp_v2"))))$plans,
    0L
  )
})

scenario(
  "F43",
  "an unpivot of columns of two units is refused, naming the units",
  situation = "A user stacks the weights of three visits into one column; the second visit's weights were recorded in pounds and the others in kilograms, each column with its unit.",
  risk = "The stacked column holds kilograms and pounds under one name, and a mean or a model over it mixes the two, with no message.",
  result = "r8unpivot() refuses the call, naming each unit and its columns, with the call of r8set() that states one unit once the cells are converted.",
  code = {
    Weights <- new_table_type(
      "UnpivotWeights",
      columns = list(
        id = type_integer(),
        w1 = column(type_double(), unit = "kg"),
        w2 = column(type_double(), unit = "[lb_av]"),
        w3 = column(type_double(), unit = "kg")
      )
    )
    w <- Weights(id = 1:2, w1 = c(70, 80), w2 = c(154, 176), w3 = c(71, 79))
    e <- refuses(r8unpivot(w, c("w1", "w2", "w3")), "unpivot_units")
    expect_match(conditionMessage(e), "[lb_av]", fixed = TRUE)
  }
)

scenario(
  "F44",
  "an unpivot of factors whose levels differ in order is refused, by label",
  situation = "A user stacks two columns of a rating, each a factor of the levels low and high; one column was built with the levels in the order high, low.",
  risk = "Stacked by their codes, the two columns give the code 1 two meanings, and half of the ratings change their label, with no message.",
  result = "r8unpivot() refuses factors of other levels or of another order, naming both sets of levels, with the conversion to type_factor_open(), whose levels an unpivot combines by label.",
  code = {
    x <- Raven(
      id = 1:2,
      r1 = factor(c("low", "high"), levels = c("low", "high")),
      r2 = factor(c("low", "high"), levels = c("high", "low"))
    )
    e <- refuses(r8unpivot(x, c("r1", "r2")), "unpivot_levels")
    expect_match(conditionMessage(e), "type_factor_open()", fixed = TRUE)
    open <- r8to_raven(
      x,
      types = list(r1 = type_factor_open(), r2 = type_factor_open()),
      verbosity = 0L
    )
    out <- r8unpivot(open, c("r1", "r2"))
    expect_identical(
      as.character(out$value),
      c("low", "low", "high", "high")
    )
  }
)

scenario(
  "F45",
  "an unpivot leaves the rules that read a stacked column, and says so",
  situation = "A user's table of visits states that the systolic pressure of the first visit is at least the diastolic one; the user stacks the systolic pressures of all visits into one column.",
  risk = "The rule names a column that the result lacks: kept, it fails to read; dropped without a word, it leaves the user believing that the result is checked by it.",
  result = "The result keeps the rules that read the repeated columns alone, and one message names each rule that it leaves.",
  code = {
    Visits <- new_table_type(
      "ScenarioRuleVisits",
      columns = list(
        patient_id = type_integer(),
        sbp_v1 = type_double(na = TRUE),
        sbp_v2 = type_double(na = TRUE),
        dbp_v1 = type_double(na = TRUE)
      ),
      rules = list(rule(patient_id >= 1L), rule(sbp_v1 >= dbp_v1))
    )
    v <- Visits(
      patient_id = 1:2,
      sbp_v1 = c(120, 130),
      sbp_v2 = c(125, NA),
      dbp_v1 = c(80, 85)
    )
    m <- expect_message(
      out <- r8unpivot(v, c("sbp_v1", "sbp_v2")),
      class = "r8_rules"
    )
    expect_match(
      conditionMessage(m),
      "Rule 2 dropped: it reads column `sbp_v1`",
      fixed = TRUE
    )
    expect_length(r8rules(out), 1L)
  }
)

scenario(
  "F46",
  "a dry run of an unpivot gives its rows and its columns before it runs",
  situation = "Before stacking the pressures of each visit, a user wants to know how many rows the long form will have once the visits without a measure are dropped, which columns it stacks, and which rules it keeps.",
  risk = "The user learns these by running the unpivot and inspecting its result: a selection by each() that takes a column of another measure, or a rule that the result leaves, is found only after the call, and only if the user looks.",
  result = "r8dry_run(r8unpivot(...)) runs every check of the call and counts the rows that drop_missing keeps without writing a cell: it gives the rows after, each column of the table kept or stacked into its value column with its types before and after, the columns that each each() selects, the levels of the names column, and each rule with whether the result keeps it; a call that the unpivot refuses is refused by the dry run with the same error.",
  code = {
    v <- visits()
    d <- r8dry_run(r8unpivot(
      v,
      each(starts_with = "sbp_"),
      values_to = "sbp",
      drop_missing = TRUE
    ))
    expect_identical(d$rows_after, 5L)
    expect_identical(
      as.data.frame(d$columns)$to[3:4],
      c("sbp", "sbp")
    )
    expect_identical(d$unpivot$levels, c("sbp_v1", "sbp_v2"))
    refuses(r8dry_run(r8unpivot(v, c("sbp_v1", "sex"))), "unpivot_kinds")
  }
)

scenario(
  "F47",
  "an unpivot column by column pairs each value with its own row",
  situation = "A user stacks the pressures of three visits of a million patients with `row_order = \"column_major\"`, which lists the rows of each visit together, and then models the pressures by the patients' ages.",
  risk = "The order lists the cells of each visit as one block; an age repeated in the order of rows of the other order sits beside the pressure of another patient, and the model fits pairs that no patient has, with no message.",
  result = "The repeated columns follow the same order as the value columns: each row holds the cells of one patient and one visit, and the result is the result of `row_order = \"row_major\"` sorted stably by the names column, for any number of threads.",
  code = {
    skip_on_cran()
    n <- 100000L
    set.seed(47L)
    x <- Raven(
      patient_id = seq_len(n),
      age = as.double(sample(18:90, n, replace = TRUE)),
      sbp_v1 = ifelse(stats::runif(n) < 0.1, NA, stats::rnorm(n, 125, 15)),
      sbp_v2 = ifelse(stats::runif(n) < 0.1, NA, stats::rnorm(n, 125, 15)),
      sbp_v3 = ifelse(stats::runif(n) < 0.1, NA, stats::rnorm(n, 125, 15))
    )
    visits <- c("sbp_v1", "sbp_v2", "sbp_v3")
    for (drop in c(FALSE, TRUE)) {
      long <- r8unpivot(
        x,
        visits,
        drop_missing = drop,
        row_order = "column_major",
        n_threads = 2L,
        verbosity = 0L
      )
      j <- as.integer(long$name)
      i <- long$patient_id
      expect_identical(long$age, x$age[i])
      cells <- as.matrix(as.data.frame(x)[visits])
      expect_identical(long$value, cells[cbind(i, j)])
      expect_identical(
        long,
        by_column(r8unpivot(
          x,
          visits,
          drop_missing = drop,
          n_threads = 1L,
          verbosity = 0L
        ))
      )
    }
  }
)

# The value of the call that the message of the condition `e` suggests, for the
# table `x`.
suggested <- function(e, x) {
  text <- sub(".*Suggestion: ", "", conditionMessage(e))
  code <- sub("\\) (gives|states) .*", ")", text)
  eval(str2lang(code), list(x = x), asNamespace("R8"))
}

test_that("the conversion that unpivot_levels suggests gives factors that unpivot", {
  x <- Raven(
    a = factor(c("lo", "hi"), levels = c("lo", "hi"), ordered = TRUE),
    b = factor(c("hi", "lo"), levels = c("hi", "lo"), ordered = TRUE)
  )
  e <- expect_error(
    r8unpivot(x, c("a", "b")),
    class = "r8_error_unpivot_levels"
  )
  y <- suppressMessages(suggested(e, x))
  expect_identical(levels(y$b), c("lo", "hi"))
  expect_identical(as.character(y$b), c("hi", "lo"))
  expect_identical(nrow(r8unpivot(y, c("a", "b"))), 4L)
  # No call gives factors of other levels one order.
  x <- Raven(
    a = factor(c("lo", "hi"), levels = c("lo", "hi"), ordered = TRUE),
    b = factor(c("hi", "top"), levels = c("hi", "top"), ordered = TRUE)
  )
  e <- expect_error(
    r8unpivot(x, c("a", "b")),
    class = "r8_error_unpivot_levels"
  )
  expect_no_match(conditionMessage(e), "Suggestion", fixed = TRUE)
})

test_that("the unit that unpivot_units suggests is stated for a declared column", {
  Weights <- new_table_type(
    "SuggestedWeights",
    columns = list(
      w1 = column(type_double(), unit = "kg"),
      w2 = type_double()
    )
  )
  x <- Weights(w1 = c(70, 80), w2 = c(71, 79))
  e <- expect_error(
    r8unpivot(x, c("w1", "w2")),
    class = "r8_error_unpivot_units"
  )
  y <- suggested(e, x)
  expect_identical(nrow(r8unpivot(y, c("w1", "w2"))), 4L)
})
