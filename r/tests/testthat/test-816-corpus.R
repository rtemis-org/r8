# test-816-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The cases of the operation `read` of the conformance corpus at the root of
# the repository (`conformance/README.md`), which the crate's tests run too: a
# delimited text, written to a file and read, or a table in memory of
# character vectors, read as `r8infer()` reads one. The runner reports each
# case and checks its skips against `conformance/hosts.json`
# (`corpus_report()`). A source package has no corpus, so the test skips
# outside the repository.

corpus_kind <- function(x) {
  if (is.factor(x)) {
    "factor"
  } else if (inherits(x, "Date")) {
    "date"
  } else if (inherits(x, "POSIXct")) {
    "posixct"
  } else if (inherits(x, "r8_civil_datetime")) {
    "civil_datetime"
  } else if (is.logical(x)) {
    "logical"
  } else if (is.integer(x)) {
    "integer"
  } else if (is.double(x)) {
    "double"
  } else {
    "character"
  }
} # /corpus_kind

corpus_cells <- function(x) {
  text <- if (is.factor(x)) {
    as.character(x)
  } else if (inherits(x, "Date")) {
    format(x)
  } else if (inherits(x, "POSIXct")) {
    format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  } else if (inherits(x, "r8_civil_datetime")) {
    # `2026-01-31T10:00:00.000000`, from the whole microseconds.
    micros <- unclass(x)
    seconds <- floor(micros / 1e6)
    text <- sprintf(
      "%s.%06d",
      format(.POSIXct(seconds, tz = "UTC"), "%Y-%m-%dT%H:%M:%S"),
      as.integer(micros - seconds * 1e6)
    )
    text[is.na(micros)] <- NA_character_
    text
  } else if (is.double(x)) {
    # A double that is not finite is written as its text: "NaN", "Infinity", or
    # "-Infinity".
    out <- as.list(x)
    out[is.nan(x)] <- list("NaN")
    out[x %in% Inf] <- list("Infinity")
    out[x %in% -Inf] <- list("-Infinity")
    return(lapply(out, function(v) if (is.numeric(v) && is.na(v)) NULL else v))
  } else {
    x
  }
  lapply(seq_along(text), function(i) if (is.na(text[[i]])) NULL else text[[i]])
} # /corpus_cells

corpus_type <- function(kind) {
  # `{"factor": [levels]}`, or `{"factor": null}` for the open factor, each with
  # `"ordered": true` for an ordered one.
  if (is.list(kind)) {
    ordered <- isTRUE(kind[["ordered"]])
    levels <- kind[["factor"]]
    if (is.null(levels)) {
      return(type_factor_open(ordered = ordered, allow_missing = TRUE))
    }
    return(type_factor(unlist(levels), ordered = ordered, allow_missing = TRUE))
  }
  switch(
    kind,
    logical = type_logical(allow_missing = TRUE),
    integer = type_integer(allow_missing = TRUE),
    double = type_double(allow_missing = TRUE),
    date = type_date(allow_missing = TRUE),
    posixct = type_posixct(allow_missing = TRUE),
    civil_datetime = type_civil_datetime(allow_missing = TRUE),
    type_character(allow_missing = TRUE)
  )
} # /corpus_type

# The rows of a table of the report as sorted texts, for comparison as a multiset.
corpus_rows <- function(rows) {
  sort(vapply(
    rows,
    function(r) {
      paste(names(r), vapply(r, format, ""), sep = "=", collapse = ";")
    },
    ""
  ))
} # /corpus_rows

run_read_case <- function(case) {
  o <- case[["options"]]
  # A table in memory: each column a vector of texts, `null` a missing cell.
  table <- lapply(case[["input"]][["table"]], function(v) {
    vapply(v, function(x) if (is.null(x)) NA_character_ else x, "")
  })
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  if (is.null(case[["input"]][["table"]])) {
    con <- file(file, "wb")
    writeBin(charToRaw(enc2utf8(case[["input"]][["text"]])), con)
    close(con)
  }
  columns <- o[["columns"]]
  type <- if (length(columns) > 0L) {
    type_table(columns = lapply(columns, corpus_type), open = TRUE)
  }
  # A JSON number reads as an integer where it is whole; a limit is a double,
  # and a factor that is not finite is its text, such as "Infinity".
  number <- function(x) if (is.null(x)) NULL else as.double(x)
  limits_of <- function(l) {
    if (is.null(l)) {
      NULL
    } else {
      limits(below = number(l[["below"]]), above = number(l[["above"]]))
    }
  }
  by_column <- function(x, f) if (length(x) == 0L) NULL else lapply(x, f)
  # `limits_refused` names the side whose factor `R8::Limits` refuses, as
  # the crate's `Limits::new()` refuses it.
  if (!is.null(case[["expect"]][["limits_refused"]])) {
    factors <- c(list(o[["limits"]]), unname(o[["limits_in"]]))
    refused <- tryCatch(
      {
        lapply(factors, limits_of)
        NULL
      },
      r8_value_error = function(e) e
    )
    return(
      !is.null(refused) &&
        identical(
          sub("^/", "", refused[["problems"]][["path"]][[1L]]),
          case[["expect"]][["limits_refused"]]
        )
    )
  }
  missing_strings <- if (is.null(o[["missing_strings"]])) {
    c("", "NA")
  } else {
    as.character(unlist(o[["missing_strings"]]))
  }
  res <- tryCatch(
    if (is.null(case[["input"]][["table"]])) {
      given <- read_arguments(
        file,
        if (!is.null(o[["chosen"]])) as.character(unlist(o[["chosen"]])),
        o[["infer_types"]] %||% "strict",
        missing_strings,
        by_column(o[["missing_strings_in"]], function(v) {
          as.character(unlist(v))
        }),
        by_column(o[["recode_in"]], unlist),
        limits_of(o[["limits"]]),
        by_column(o[["limits_in"]], limits_of),
        o[["categorical_text_max_levels"]],
        o[["categorical_integer_max_levels"]],
        NULL,
        TRUE,
        o[["delimiter"]] %||% ",",
        NULL,
        o[["time_zone"]],
        keep_text_in = as.character(unlist(o[["keep_text_in"]])),
        missing_if_quoted = o[["missing_if_quoted"]] %||% TRUE
      )
      filter <- if (!is.null(o[["filter"]])) {
        corpus_rule(list(invariant = o[["filter"]]))
      }
      read_file(file, type, given, 1000L, filter = filter)
    } else {
      read_columns(
        table,
        declared_columns(type),
        o[["infer_types"]] %||% "strict",
        missing_strings,
        by_column(o[["missing_strings_in"]], function(v) {
          as.character(unlist(v))
        }),
        by_column(o[["recode_in"]], unlist),
        limits_of(o[["limits"]]),
        by_column(o[["limits_in"]], limits_of),
        o[["categorical_text_max_levels"]],
        o[["categorical_integer_max_levels"]],
        o[["time_zone"]],
        "x",
        keep_text_in = as.character(unlist(o[["keep_text_in"]]))
      )
    },
    r8_file_error = function(e) e,
    r8_argument_error = function(e) e
  )
  expect <- case[["expect"]]
  if (inherits(res, "r8_argument_error")) {
    return(identical(
      sub("[.]$", "", res[["headline"]]),
      expect[["refused"]]
    ))
  }
  if (!is.null(expect[["refused"]])) {
    return(FALSE)
  }
  if (inherits(res, "r8_file_error")) {
    line <- as.integer(sub(".* line ([0-9]+).*", "\\1", conditionMessage(res)))
    return(identical(line, as.integer(expect[["malformed"]][["line"]])))
  }
  # The columns of original texts, by the columns they are of.
  of <- res[["of"]]
  got_texts <- lapply(names(of), function(k) {
    corpus_cells(res[["columns"]][[k]])
  })
  names(got_texts) <- unname(of)
  res[["columns"]] <- res[["columns"]][setdiff(
    names(res[["columns"]]),
    names(of)
  )]
  if (!is.null(expect[["texts"]])) {
    want_texts <- expect[["texts"]]
    ok <- identical(sort(names(got_texts)), sort(names(want_texts))) &&
      all(vapply(
        names(want_texts),
        function(k) identical(got_texts[[k]], want_texts[[k]]),
        NA
      ))
    if (!ok) {
      return(FALSE)
    }
  }
  got <- lapply(res[["columns"]], function(x) {
    out <- list(kind = corpus_kind(x), cells = corpus_cells(x))
    if (is.factor(x)) {
      out[["levels"]] <- as.list(levels(x))
      out[["ordered"]] <- is.ordered(x)
    }
    out
  })
  want <- lapply(expect[["columns"]], function(c) {
    out <- list(kind = c[["kind"]], cells = c[["cells"]])
    if (!is.null(c[["levels"]])) {
      out[["levels"]] <- c[["levels"]]
      out[["ordered"]] <- isTRUE(c[["ordered"]])
    }
    out
  })
  same_cells <- function(a, b) {
    length(a) == length(b) &&
      all(mapply(
        function(x, y) {
          if (is.null(x) || is.null(y)) {
            is.null(x) && is.null(y)
          } else if (is.numeric(x) && is.numeric(y)) {
            as.double(x) == as.double(y)
          } else {
            identical(x, y)
          }
        },
        a,
        b
      ))
  }
  ok <- identical(sort(names(got)), sort(names(want))) &&
    all(vapply(
      names(want),
      function(k) {
        identical(got[[k]][["kind"]], want[[k]][["kind"]]) &&
          identical(
            unlist(got[[k]][["levels"]]),
            unlist(want[[k]][["levels"]])
          ) &&
          identical(got[[k]][["ordered"]], want[[k]][["ordered"]]) &&
          same_cells(got[[k]][["cells"]], want[[k]][["cells"]])
      },
      NA
    ))
  unread <- res[["unread"]]
  got_unread <- lapply(seq_len(nrow(unread)), function(i) {
    list(
      column = unread[["column"]][[i]],
      text = unread[["text"]][[i]],
      cells = as.integer(unread[["cells"]][[i]]),
      first_row = unread[["rows"]][[i]][[1L]] - 1L
    )
  })
  replaced <- res[["replaced"]]
  got_replaced <- lapply(seq_len(nrow(replaced)), function(i) {
    list(
      column = replaced[["column"]][[i]],
      text = replaced[["text"]][[i]],
      value = if (is.na(replaced[["value"]][[i]])) {
        "NULL"
      } else {
        replaced[["value"]][[i]]
      },
      cells = as.integer(replaced[["cells"]][[i]]),
      first_row = replaced[["first_row"]][[i]] - 1L,
      why = replaced[["why"]][[i]]
    )
  })
  decided <- res[["decided"]]
  got_decided <- lapply(seq_len(nrow(decided)), function(i) {
    k <- decided[["column"]][[i]]
    list(
      column = k,
      kind = corpus_kind(res[["columns"]][[k]]),
      again = decided[["again"]][[i]]
    )
  })
  lines <- res[["lines"]]
  got_lines <- lapply(seq_along(lines[["line"]]), function(i) {
    list(
      line = as.integer(lines[["line"]][[i]]),
      cells = lines[["cells"]][[i]]
    )
  })
  as_rows <- function(rows, fields) {
    lapply(rows, function(r) {
      r <- r[fields]
      if ("value" %in% fields && is.null(r[["value"]])) {
        r[["value"]] <- "NULL"
      }
      r[["cells"]] <- as.integer(r[["cells"]])
      if (!is.null(r[["first_row"]])) {
        r[["first_row"]] <- as.integer(r[["first_row"]])
      }
      r
    })
  }
  for (part in list(
    list("unread", got_unread, c("column", "text", "cells", "first_row")),
    list(
      "replaced",
      got_replaced,
      c("column", "text", "value", "cells", "first_row", "why")
    ),
    list("decided", got_decided, c("column", "kind", "again")),
    list("lines", got_lines, c("line", "cells"))
  )) {
    want_rows <- expect[[part[[1L]]]]
    if (!is.null(want_rows)) {
      wanted <- as_rows(want_rows, part[[3L]])
      if (part[[1L]] == "decided") {
        wanted <- lapply(wanted, function(r) {
          r[["cells"]] <- NULL
          r
        })
      }
      ok <- ok && identical(corpus_rows(part[[2L]]), corpus_rows(wanted))
    }
  }
  ok
} # /run_read_case

test_that("the read cases of the conformance corpus pass", {
  dir <- corpus_dir("read")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  suites <- corpus_suites(dir)
  report <- corpus_report("read", "read", runner = "R8 files")
  n <- 0L
  for (suite in names(suites)) {
    for (case in suites[[suite]][["cases"]]) {
      if (!identical(case[["op"]], "read")) {
        next
      }
      report$start(paste0("read/", suite), case)
      if (report$skip_listed()) {
        next
      }
      report$run(expect_true(run_read_case(case), label = case[["id"]]))
      n <- n + 1L
    }
  }
  report$close()
  expect_gte(n, 25L)
})
