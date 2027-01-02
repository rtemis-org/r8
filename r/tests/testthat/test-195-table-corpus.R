# test-195-table-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# R's functions `x[i, j]`, `r8select()`, `r8drop()`, `r8sort()`, `r8rename()`,
# `r8set_levels()`, `r8rename_levels()`, `rbind()`, and `r8convert()` give the
# result tables, the refusals, and the messages of the cases of `index`, `take`,
# `select`, `drop`, `sort`, `rename`, `set_levels`, `rename_levels`, `bind`,
# `convert`, and `declared_again` of the conformance corpus.
#
# A result table is checked in four layers: its hash against the reference
# hash, its document against the expected document with the members of each
# object in any order, its type, and its `.r8d` file, which reads back to the same hash and writes again to
# the same bytes. A refusal and each message compare each part of the
# condition exactly. A source package has no corpus, so the test skips outside
# the repository.

# The paths at which two canonical documents differ, for the message of a
# failure.
table_diff <- function(a, b, at = "") {
  if (identical(a, b)) {
    return(character())
  }
  if (!is.list(a) || !is.list(b)) {
    return(at)
  }
  keys <- union(names(a), names(b))
  if (is.null(keys)) {
    if (length(a) != length(b)) {
      return(at)
    }
    keys <- seq_along(a)
  }
  unlist(lapply(keys, function(k) {
    table_diff(a[[k]], b[[k]], paste0(at, "/", k))
  }))
}

# The parts of a condition of R8, as a case states them, read from its printed
# text: the first line is the headline and ` [code]`; the lines before the
# first label are the detail; a line `Expected:` or `Received:` after a
# group's line, which ends in the group's code, belongs to the group, in the
# detail; another line `    Expected: `, `    Received: `,
# `       Cause: `, or `  Suggestion: ` begins a part; after a suggestion, a
# line of 14 spaces and text is the next suggestion, aligned with the first,
# and a line of 16 spaces continues the suggestion; another line without a
# label continues the part before it. The case
# then compares with the text that the user reads.
table_condition <- function(cnd) {
  lines <- strsplit(sub("\n$", "", conditionMessage(cnd)), "\n")[[1L]]
  first <- regmatches(
    lines[[1L]],
    regexec("^(.*) \\[([a-z0-9_]+)\\]$", lines[[1L]])
  )[[1L]]
  out <- list(code = first[[3L]], headline = first[[2L]])
  # Every label ends at the 13th column.
  label <- "^ *(Expected|Received|Cause|Suggestion): (.*)$"
  at_label <- function(line) {
    m <- regexpr(":", line, fixed = TRUE)
    m == 13L
  }
  in_group <- FALSE
  key <- "detail"
  for (line in lines[-1L]) {
    m <- regmatches(line, regexec(label, line))[[1L]]
    group_line <- grepl("^  [^ ].* \\[[a-z0-9_]+\\]$", line)
    if (identical(key, "detail") && group_line) {
      in_group <- TRUE
    }
    group_label <- in_group &&
      length(m) > 0L &&
      m[[2L]] %in% c("Expected", "Received")
    if (length(m) > 0L && at_label(line) && !group_label) {
      key <- tolower(m[[2L]])
      text <- m[[3L]]
      if (identical(key, "suggestion")) {
        out[["suggestions"]] <- c(out[["suggestions"]], text)
        next
      }
      out[[key]] <- text
    } else if (identical(key, "suggestion") && grepl("^ {14}[^ ]", line)) {
      out[["suggestions"]] <- c(out[["suggestions"]], substring(line, 15L))
    } else if (identical(key, "suggestion")) {
      n <- length(out[["suggestions"]])
      out[["suggestions"]][[n]] <- paste0(
        out[["suggestions"]][[n]],
        "\n",
        sub("^ {16}", "", line)
      )
    } else {
      out[[key]] <- if (is.null(out[[key]])) {
        line
      } else {
        paste0(out[[key]], "\n", line)
      }
    }
  }
  if (is.null(out[["suggestions"]])) {
    out[["suggestions"]] <- character()
  }
  # Each suggestion but the last ends in `;`.
  n <- length(out[["suggestions"]])
  if (n > 1L) {
    out[["suggestions"]][-n] <- sub(";$", "", out[["suggestions"]][-n])
  }
  out[c(
    "code",
    "headline",
    "detail",
    "expected",
    "received",
    "cause",
    "suggestions"
  )[
    c(
      "code",
      "headline",
      "detail",
      "expected",
      "received",
      "cause",
      "suggestions"
    ) %in%
      names(out)
  ]]
}

# The parts of a condition of a case, in the order of `table_condition()`.
table_expected_condition <- function(c) {
  out <- list(
    code = c[["code"]],
    headline = c[["headline"]],
    detail = c[["detail"]],
    expected = c[["expected"]],
    received = c[["received"]],
    cause = c[["cause"]],
    suggestions = as.character(unlist(c[["suggestions"]]))
  )
  out[!vapply(out, is.null, TRUE)]
}

# The type object of a table type that `r8_declare_type()` registered from
# the IR of a suite, with the class and the name that `declare()` gives the
# type objects of table types.
table_type_object <- function(qname) {
  structure(
    function(...) NULL,
    class = c("r8_table_type", "r8_type", "function"),
    r8_name = qname
  )
}

# A condition's parts as one line of text, for the message of a failure.
table_text <- function(x) {
  paste(deparse(x, width.cutoff = 500L), collapse = " ")
}

# The R object of an index of a case: a vector as its JSON array writes it, or
# a tagged node as its tag states.
table_index <- function(x) {
  if (is.null(x)) {
    return(quote(expr = ))
  }
  if (length(x) == 0L && is.list(x) && is.null(names(x))) {
    return(integer())
  }
  conform_object(x)
}

test_that("R's functions give the tables and the refusals of the corpus", {
  dir <- corpus_dir("table")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  report <- corpus_report(
    "table",
    c(
      "index",
      "take",
      "select",
      "drop",
      "sort",
      "rename",
      "set_levels",
      "rename_levels",
      "nan_to_missing",
      "omit_missing",
      "require_nonmissing",
      "bind",
      "convert",
      "declared_again"
    )
  )
  out <- file.path(dirname(dirname(dir)), "target", "conformance", "R8")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  suites <- corpus_suites(dir)
  expect_setequal(
    names(suites),
    c(
      "bind.json",
      "columns.json",
      "convert.json",
      "declared-again.json",
      "deduplicate.json",
      "distributions.json",
      "index.json",
      "levels.json",
      "nan-to-missing.json",
      "omit-missing.json",
      "require-nonmissing.json",
      "pairwise-cor.json",
      "rename.json",
      "rows-at-extremes.json",
      "rows-sampled.json",
      "schema.json",
      "select.json",
      "sort.json",
      "take.json"
    )
  )
  ran <- 0L
  # The rows of `R8::Columns` are the next test's, and the core alone has the
  # operations `deduplicate`, `distributions`, `pairwise_cor`,
  # `rows_at_extremes`, and `rows_sampled`.
  others <- c(
    "columns.json",
    "deduplicate.json",
    "distributions.json",
    "pairwise-cor.json",
    "rows-at-extremes.json",
    "rows-sampled.json",
    "schema.json"
  )
  for (file in setdiff(names(suites), others)) {
    suite <- suites[[file]]
    versions <- list()
    integers <- list()
    for (doc in suite[["ir"]]) {
      ns <- doc[["namespace"]]
      for (t in doc[["types"]]) {
        q <- paste0(ns, "::", t[["name"]])
        versions[[q]] <- t[["version"]]
        integers[[q]] <- unlist(lapply(t[["columns"]], function(column) {
          if (identical(column[["type"]][["kind"]], "integer")) column[["name"]]
        }))
      }
    }
    declare_types <- function(docs) {
      for (doc in docs) {
        ns <- doc[["namespace"]]
        # R declares its own namespace when it loads.
        for (t in if (!identical(ns, "R8")) doc[["types"]]) {
          expect_null(r8_declare_type(t, ns, paste0(ns, "::", t[["name"]])))
        }
      }
    }
    declare_types(suite[["ir"]])
    value_of <- function(type, doc, tagged) {
      if (tagged) {
        # A JSON number reads as a double; a declared integer column takes
        # its integers here, so that the construction converts nothing.
        columns <- as.list(conform_object(doc))
        for (n in intersect(integers[[type]], names(columns))) {
          columns[[n]] <- as.integer(columns[[n]])
        }
        return(r8_new_value(columns, type, ""))
      }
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
    for (case in suite[["cases"]]) {
      report$start(paste0("table/", file), case)
      id <- case[["id"]]
      op <- case[["op"]]
      o <- case[["options"]]
      want <- case[["expect"]]
      where <- paste0(sub("[.]json$", "", file), ":", id)
      texts <- !is.null(want[["refused"]]) || !is.null(want[["messages"]])
      if (report$skip_listed()) {
        next
      }
      if (texts && !identical(o[["syntax"]], "R")) {
        report$skip("texts of another syntax")
        next
      }
      tagged <- !is.null(case[["requires"]])
      call <- switch(
        op,
        index = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          if (identical(o[["form"]], "x[j]")) {
            j <- table_index(o[["j"]])
            function() x[j]
          } else {
            e <- as.call(list(
              quote(`[`),
              quote(x),
              table_index(o[["i"]]),
              table_index(o[["j"]])
            ))
            function() eval(e)
          }
        },
        take = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          rows <- as.integer(unlist(o[["rows"]])) + 1L
          columns <- o[["columns"]]
          j <- if (!is.null(columns[["names"]])) {
            as.character(unlist(columns[["names"]]))
          } else {
            as.integer(unlist(columns[["positions"]])) + 1L
          }
          function() x[rows, j]
        },
        select = ,
        drop = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          columns <- o[["columns"]]
          # The names that `each()` takes unnamed, then its arguments.
          selected <- function(arguments) {
            a <- lapply(arguments, function(v) as.character(unlist(v)))
            given <- a[["names"]]
            a[["names"]] <- NULL
            do.call(each, c(as.list(given), a))
          }
          j <- if (!is.null(columns[["each"]])) {
            selected(columns[["each"]])
          } else if (!is.null(columns[["list"]])) {
            lapply(columns[["list"]], function(item) {
              if (is.character(item)) item else selected(item[["each"]])
            })
          } else {
            as.character(unlist(columns[["names"]]))
          }
          f <- if (identical(op, "select")) r8select else r8drop
          function() f(x, j)
        },
        sort = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          by <- as.character(unlist(o[["by"]]))
          down <- if (!is.null(o[["descending"]])) {
            as.character(unlist(o[["descending"]]))
          }
          function() r8sort(x, by, descending = down)
        },
        rename = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          from <- as.character(unlist(o[["from"]]))
          to <- as.character(unlist(o[["to"]]))
          function() r8rename(x, from, to)
        },
        set_levels = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          levels <- if (!is.null(o[["levels"]])) {
            as.character(unlist(o[["levels"]]))
          }
          function() r8set_levels(x, o[["column"]], levels)
        },
        rename_levels = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          from <- as.character(unlist(o[["from"]]))
          to <- as.character(unlist(o[["to"]]))
          function() r8rename_levels(x, o[["column"]], from, to)
        },
        nan_to_missing = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          columns <- if (!is.null(o[["columns"]])) {
            as.character(unlist(o[["columns"]]))
          }
          function() r8nan_to_missing(x, columns)
        },
        omit_missing = ,
        require_nonmissing = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          columns <- if (!is.null(o[["columns"]])) {
            as.character(unlist(o[["columns"]]))
          }
          f <- if (case[["op"]] == "omit_missing") {
            r8omit_missing
          } else {
            r8require_nonmissing
          }
          function() f(x, columns)
        },
        bind = {
          tables <- lapply(case[["input"]], function(t) {
            value_of(t[["type"]], t[["document"]], tagged)
          })
          function() do.call(rbind, tables)
        },
        convert = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          to <- table_type_object(o[["to"]])
          reorder <- isTRUE(o[["reorder_levels"]])
          zones <- isTRUE(o[["convert_zones"]])
          function() {
            r8convert(x, to, reorder_levels = reorder, convert_zones = zones)
          }
        },
        declared_again = {
          x <- value_of(case[["type"]], case[["input"]], tagged)
          declare_types(corpus_ir(list(o[["declared"]])))
          if (identical(o[["operation"]], "sort")) {
            by <- as.character(unlist(o[["by"]]))
            function() r8sort(x, by)
          } else if (identical(o[["operation"]], "update")) {
            function() r8update(x)
          } else {
            y <- value_of(case[["type"]], case[["input"]], tagged)
            if (identical(o[["operation"]], "bind")) {
              function() rbind(x, y)
            } else {
              function() rbind(y, x)
            }
          }
        },
        stop("the runner has no operation ", op)
      )
      messages <- list()
      got <- tryCatch(
        withCallingHandlers(
          call(),
          message = function(m) {
            messages[[length(messages) + 1L]] <<- table_condition(m)
            invokeRestart("muffleMessage")
          }
        ),
        error = function(e) structure(list(e), class = "table_refused")
      )
      problems <- character()
      if (!is.null(want[["refused"]])) {
        if (!inherits(got, "table_refused")) {
          problems <- "the call gave a value; the case expects a refusal"
        } else {
          g <- table_condition(got[[1L]])
          # A typed function refuses the table as its argument: the case states
          # what the problem says of the table.
          if (
            identical(op, "declared_again") &&
              identical(g[["code"]], "value_problems_argument")
          ) {
            p <- got[[1L]][["problems"]]
            made <- sub("^.*, found one ", "", p[["expected"]])
            g <- list(
              code = p[["code"]],
              headline = paste0("The table was ", made, "."),
              suggestions = character()
            )
          }
          w <- table_expected_condition(want[["refused"]])
          for (k in union(names(g), names(w))) {
            if (!identical(g[[k]], w[[k]])) {
              problems <- c(
                problems,
                paste0(
                  "refusal ",
                  k,
                  ": R gives ",
                  encodeString(paste(g[[k]], collapse = " | "), quote = "\""),
                  "; the case states ",
                  encodeString(paste(w[[k]], collapse = " | "), quote = "\"")
                )
              )
            }
          }
        }
        hash <- NULL
      } else if (inherits(got, "table_refused")) {
        problems <- paste("refused:", conditionMessage(got[[1L]]))
        hash <- NULL
      } else {
        value <- want[["value"]]
        hash <- r8hash(got)
        if (!identical(hash, value[["hash"]])) {
          problems <- c(
            problems,
            paste0(
              "hash ",
              hash,
              "; the case states ",
              value[["hash"]]
            )
          )
        }
        doc <- corpus_document(got)
        type <- doc[["$type"]]
        doc <- doc[setdiff(names(doc), c("$type", "$types", "$declarations"))]
        diff <- table_diff(
          table_canon(doc),
          table_canon(value[["document"]])
        )
        if (length(diff) > 0L) {
          problems <- c(
            problems,
            paste0(
              "the document differs at ",
              paste(diff, collapse = ", "),
              ": R gives ",
              paste(deparse(doc), collapse = "")
            )
          )
        }
        if (!identical(type, value[["type"]])) {
          problems <- c(
            problems,
            paste0(
              "type ",
              type,
              "; the case states ",
              value[["type"]]
            )
          )
        }
        # The `.r8d` file reads back to the same hash and writes again to the
        # same bytes; it is kept for the comparison of two hosts' files.
        f <- file.path(out, paste0("table-", sub("[.]json$", "", file)))
        dir.create(f, showWarnings = FALSE)
        f <- file.path(f, paste0(id, ".r8d"))
        r8write(got, f, overwrite = TRUE, verbosity = 0L)
        back <- r8read(f, verbosity = 0L)
        again <- tempfile(fileext = ".r8d")
        r8write(back, again, verbosity = 0L)
        if (!identical(r8hash(back), hash)) {
          problems <- c(problems, "the `.r8d` file reads back to another hash")
        }
        if (!identical(readBin(f, "raw", 1e6), readBin(again, "raw", 1e6))) {
          problems <- c(problems, "the `.r8d` file writes again to other bytes")
        }
        unlink(again)
      }
      want_messages <- lapply(want[["messages"]], table_expected_condition)
      if (!identical(messages, want_messages)) {
        problems <- c(
          problems,
          paste0(
            "messages: R gives ",
            paste(vapply(messages, table_text, ""), collapse = ", "),
            "; the case states ",
            paste(vapply(want_messages, table_text, ""), collapse = ", ")
          )
        )
      }
      if (!is.null(hash)) {
        report$hash(hash)
      }
      report$run(expect_identical(problems, character(), info = where))
      if (identical(op, "declared_again")) {
        declare_types(suite[["ir"]])
      }
      ran <- ran + 1L
    }
  }
  report$close()
  expect_gte(ran, 50L)
})


test_that("r8columns() gives the rows of R8::Columns of the corpus", {
  dir <- corpus_dir("table")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  report <- corpus_report("columns", "columns")
  suite <- corpus_suites(dir)[["columns.json"]]
  versions <- list()
  for (doc in suite[["ir"]]) {
    for (t in doc[["types"]]) {
      versions[[paste0(doc[["namespace"]], "::", t[["name"]])]] <- t[[
        "version"
      ]]
      expect_null(r8_declare_type(
        t,
        doc[["namespace"]],
        paste0(doc[["namespace"]], "::", t[["name"]])
      ))
    }
  }
  texts <- c(
    "name",
    "base_type",
    "type",
    "unit",
    "description",
    "of",
    "source_name"
  )
  for (case in suite[["cases"]]) {
    report$start("table/columns.json", case)
    type <- case[["type"]]
    doc <- c(
      list(
        `$type` = type,
        `$types` = stats::setNames(list(versions[[type]]), type)
      ),
      case[["input"]]
    )
    res <- r8_value_from_document(corpus_json(doc), type, FALSE)
    rows <- case[["expect"]][["columns"]]
    report$run({
      expect_null(res[["errors"]], info = case[["id"]])
      got <- r8columns(res[["value"]])
      for (k in texts) {
        want <- vapply(rows, function(r) r[[k]] %||% NA_character_, "")
        expect_identical(
          as.character(got[[k]]),
          if (k == "type") r_types(want) else want,
          info = paste(case[["id"]], k)
        )
      }
      for (k in c("sensitive", "unique", "declared")) {
        want <- vapply(rows, function(r) r[[k]], NA)
        expect_identical(
          as.logical(got[[k]]),
          want,
          info = paste(case[["id"]], k)
        )
      }
    })
  }
  report$close()
})

test_that("r8schema() gives the type of the corpus's tables", {
  dir <- corpus_dir("table")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  report <- corpus_report("schema", "schema")
  suite <- corpus_suites(dir)[["schema.json"]]
  versions <- list()
  for (doc in suite[["ir"]]) {
    for (t in doc[["types"]]) {
      versions[[paste0(doc[["namespace"]], "::", t[["name"]])]] <- t[[
        "version"
      ]]
      expect_null(r8_declare_type(
        t,
        doc[["namespace"]],
        paste0(doc[["namespace"]], "::", t[["name"]])
      ))
    }
  }
  for (case in suite[["cases"]]) {
    report$start("table/schema.json", case)
    type <- case[["type"]]
    doc <- c(
      list(
        `$type` = type,
        `$types` = stats::setNames(list(versions[[type]]), type)
      ),
      case[["input"]]
    )
    res <- r8_value_from_document(corpus_json(doc), type, FALSE)
    report$run({
      expect_null(res[["errors"]], info = case[["id"]])
      got <- r8_json_parse(r8to_json(r8schema(res[["value"]])))
      expect_identical(got, case[["expect"]][["type"]], info = case[["id"]])
    })
  }
  report$close()
})
