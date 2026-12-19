# helper-corpus.R
# ::R8.io::
# 2026- EDG rtemis.org

# The suites of the conformance corpus at `conformance` that hold a case of
# one of the operations `ops`, by their paths from `conformance`
# (`<area>/<suite>.json`), each read by jsonlite.
corpus_suites_of <- function(conformance, ops) {
  from_json <- getExportedValue("jsonlite", "fromJSON")
  areas <- setdiff(
    list.dirs(conformance, full.names = FALSE, recursive = FALSE),
    "tools"
  )
  out <- list()
  for (area in areas) {
    for (file in list.files(file.path(conformance, area), "[.]json$")) {
      path <- file.path(conformance, area, file)
      text <- paste(
        readLines(path, encoding = "UTF-8", warn = FALSE),
        collapse = "\n"
      )
      holds <- vapply(
        ops,
        function(op) grepl(paste0("\"op\": *\"", op, "\""), text),
        NA
      )
      if (any(holds)) {
        out[[file.path(area, file)]] <- from_json(text, simplifyVector = FALSE)
      }
    }
  }
  out
} # /R8.io::corpus_suites_of


# The report of R8.io's runner of the operations `ops` of the conformance
# corpus at `conformance`, the runner `R8.io` of the host `R` in
# `conformance/hosts.json` (`conformance/README.md`, "Hosts and reports").
# `skipped()` gives the reason that the runner's `skips` lists for a case, or
# `NULL`; `add()` records a case's status, `passed`, `failed`, or `skipped`,
# with the reason of a skip or a failure. `close()` writes one line of JSON for
# each case to `target/conformance/R8.io/<name>.jsonl` at the root of the
# repository, and expects that the runner ran every case of `ops` in
# `suites`, other than a case that its `skips` lists and a case each of whose
# `requires` is a fact of the host's `may_skip`; that it ran no listed case;
# and that each listed skip names a case of `ops`.
corpus_report <- function(conformance, suites, name, ops) {
  from_json <- getExportedValue("jsonlite", "fromJSON")
  to_json <- getExportedValue("jsonlite", "toJSON")
  hosts <- from_json(
    file.path(conformance, "hosts.json"),
    simplifyVector = FALSE
  )[["hosts"]][["R"]]
  runner <- hosts[["runners"]][["R8.io"]]
  missing <- setdiff(ops, unlist(runner[["runs"]]))
  if (length(missing) > 0L) {
    stop("conformance/hosts.json: R8.io runs no ", missing[[1L]])
  }
  skips <- runner[["skips"]]
  may_skip <- unlist(hosts[["may_skip"]])
  key_of <- function(suite, case) {
    paste0(sub("[.]json$", "", suite), ":", case[["id"]])
  }
  cases <- list()
  add <- function(suite, case, status, reason = NULL) {
    line <- list(
      suite = suite,
      id = case[["id"]],
      op = case[["op"]],
      status = status
    )
    line[["reason"]] <- reason
    cases[[key_of(suite, case)]] <<- line
    invisible(status)
  }
  skipped <- function(suite, case) {
    skips[[key_of(suite, case)]]
  }
  close <- function() {
    out <- file.path(dirname(conformance), "target", "conformance", "R8.io")
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    lines <- vapply(
      cases,
      function(x) as.character(to_json(x, auto_unbox = TRUE)),
      "",
      USE.NAMES = FALSE
    )
    writeLines(lines, file.path(out, paste0(name, ".jsonl")))
    problems <- character()
    keys <- character()
    for (suite in names(suites)) {
      for (case in suites[[suite]][["cases"]]) {
        if (!case[["op"]] %in% ops) {
          next
        }
        key <- key_of(suite, case)
        keys <- c(keys, key)
        got <- cases[[key]]
        listed <- !is.null(skips[[key]])
        may <- length(case[["requires"]]) > 0L &&
          all(unlist(case[["requires"]]) %in% may_skip)
        if (is.null(got)) {
          problems <- c(problems, paste(key, "did not run"))
        } else if (identical(got[["status"]], "skipped") && !listed && !may) {
          problems <- c(
            problems,
            paste0(
              key,
              " skipped (",
              got[["reason"]],
              "), and conformance/hosts.json lists no skip"
            )
          )
        } else if (listed && !identical(got[["status"]], "skipped")) {
          problems <- c(problems, paste(key, "ran, and its skip is listed"))
        }
      }
    }
    for (key in setdiff(names(skips), keys)) {
      problems <- c(
        problems,
        paste0(
          "conformance/hosts.json: R8.io skips ",
          key,
          ", which is no case of its operations"
        )
      )
    }
    expect_identical(problems, character())
  }
  list(add = add, skipped = skipped, close = close)
} # /R8.io::corpus_report
