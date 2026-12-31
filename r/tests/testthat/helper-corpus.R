# helper-corpus.R
# ::R8::
# 2026- EDG rtemis.org

# The directory `area` of the conformance corpus at the root of the repository
# (`conformance/README.md`), or `NULL` outside the repository: a source package
# has no corpus.
corpus_dir <- function(area) {
  dir <- normalizePath(test_path(), mustWork = FALSE)
  repeat {
    if (file.exists(file.path(dir, "conformance", "corpus.schema.json"))) {
      return(file.path(dir, "conformance", area))
    }
    up <- dirname(dir)
    if (identical(up, dir)) {
      return(NULL)
    }
    dir <- up
  }
}

# The suites of the corpus's directory `area`, each read as R8 reads JSON,
# with the IR documents of its `ir` as the declaration functions build them
# (`corpus_ir()`).
corpus_suites <- function(dir) {
  files <- list.files(dir, pattern = "[.]json$", full.names = TRUE)
  stats::setNames(
    lapply(files, function(file) {
      suite <- r8_json_parse(paste(
        readLines(file, encoding = "UTF-8", warn = FALSE),
        collapse = "\n"
      ))
      if (!is.null(suite[["ir"]])) {
        suite[["ir"]] <- corpus_ir(suite[["ir"]])
      }
      suite
    }),
    basename(files)
  )
}

# The IR document `ir` of a suite, or each of a list of them, as the
# declaration functions build it: each number where no declared type decides
# its kind, in a rule or an extension, read in R8's JSON form, a plain number
# as a double and `{"$integer": n}` as an integer.
corpus_ir <- function(ir) {
  if (is.null(names(ir))) {
    return(lapply(ir, corpus_ir))
  }
  r8_ir_parse(r8_ir_json(ir))
}

# Expects that the messages on `NaN` of `call`, a quoted call at verbosity 0, are
# those that the case states in `nan`, their headlines in order.
expect_corpus_nan <- function(call, nan, id, env = parent.frame()) {
  said <- character()
  call[["verbosity"]] <- 1L
  withCallingHandlers(
    eval(call, env),
    message = function(m) {
      if (identical(m[["code"]], "calculation_nan")) {
        said <<- c(said, m[["headline"]])
      }
      invokeRestart("muffleMessage")
    }
  )
  # The case states a key's missing value in the host-neutral syntax.
  stated <- gsub("= a missing value", "= NA", unlist(nan), fixed = TRUE)
  expect_identical(said, as.character(stated), info = id)
}

# A parsed JSON value with the members of each object in code point order and
# each number a double, so that two documents compare as their canonical
# texts do.
table_canon <- function(x) {
  if (is.numeric(x)) {
    return(as.double(x))
  }
  if (!is.list(x)) {
    return(x)
  }
  x <- lapply(x, table_canon)
  if (!is.null(names(x))) {
    x <- x[order(names(x), method = "radix")]
  }
  x
}

# The JSON document of the table `x` of a case, as a list. r8to_json() refuses a
# sensitive column, so the document of a table with one is that of its cells
# with the marks stated, under the table's own type.
corpus_document <- function(x) {
  cols <- r8columns(x)
  marked <- cols[["name"]][cols[["sensitive"]]]
  if (length(marked) == 0L) {
    return(r8_json_parse(r8to_json(x)))
  }
  plain <- r8set(
    r8to_raven(x),
    sensitive = stats::setNames(rep(FALSE, length(marked)), marked),
    verbosity = 0L
  )
  doc <- r8_json_parse(r8to_json(plain))
  type <- class(x)[[1L]]
  if (type != "R8::Raven") {
    # A declared type states its columns and rules, which a raven's document holds.
    doc <- doc[setdiff(names(doc), c("$columns", "$order", "$facts", "$rules"))]
  }
  doc[["$type"]] <- type
  for (name in intersect(marked, names(doc[["$columns"]]))) {
    doc[["$columns"]][[name]][["sensitive"]] <- TRUE
  }
  doc
}

# An expression of the rule dialect of a case, as the list that `rule()` holds,
# its numbers read in R8's JSON form; one that the dialect refuses is the error
# of its code.
corpus_logic <- function(x) {
  unwrap(r8_logic_parse(r8_ir_json(x)))
}

# A rule of a case, `{"id", "invariant", "when", "description"}`, as `rule()`
# builds it from the same expressions.
corpus_rule <- function(r) {
  out <- list(
    id = r[["id"]],
    invariant = corpus_logic(r[["invariant"]]),
    when = if (!is.null(r[["when"]])) corpus_logic(r[["when"]]),
    description = r[["description"]]
  )
  structure(out[!vapply(out, is.null, NA)], class = "r8_rule")
}

# The types and the functions of the IR document `ir` of a suite, each
# declared in the document's namespace, which R declares itself where it is
# `R8`; the version of each type, by qualified name.
corpus_declare <- function(ir) {
  ns <- ir[["namespace"]]
  versions <- list()
  for (t in ir[["types"]]) {
    if (!identical(ns, "R8")) {
      expect_null(r8_declare_type(t, ns, paste0(ns, "::", t[["name"]])))
    }
    versions[[paste0(ns, "::", t[["name"]])]] <- t[["version"]]
  }
  for (f in ir[["functions"]]) {
    expect_type(
      r8_declare_function(f, ns, paste0(ns, "::", f[["name"]])),
      "character"
    )
  }
  versions
}

# The table value of the document `doc` of a case, of the qualified type
# `type`, whose version `versions` gives.
corpus_value <- function(doc, type, versions) {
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

# The entries of a case, each `{"expr": ..., "name": ..., "names": [...]}`, as
# the values that `calc(expr, names = )` builds of the expressions, each named by its
# entry's name or unnamed.
corpus_calcs <- function(entries) {
  out <- lapply(entries, function(e) {
    if (!is.null(e[["type"]])) {
      stop("the runner builds no entry that states a `type`")
    }
    names <- e[["names"]]
    structure(
      list(
        expr = corpus_logic(e[["expr"]]),
        call = quote(corpus),
        functions = list(),
        type = NULL,
        names = if (!is.null(names)) as.character(unlist(names))
      ),
      class = "r8_calc"
    )
  })
  names(out) <- vapply(
    entries,
    function(e) if (is.null(e[["name"]])) "" else e[["name"]],
    ""
  )
  out
}

# The codes of the problems of the refusal `cnd`, in order, from its table
# `problems`; where it has none, as its text writes each at the end of its
# problem's line, or the refusal's own code, at the end of its headline. A hint
# may hold brackets, as `x[[key]]`, within its line. The crate's runner checks
# the paths into an expression.
corpus_problem_codes <- function(cnd) {
  if (!is.null(cnd[["problems"]])) {
    return(cnd[["problems"]][["code"]])
  }
  lines <- strsplit(conditionMessage(cnd), "\n", fixed = TRUE)[[1L]]
  ends <- grep(" \\[[a-z0-9_]+\\]$", lines, value = TRUE)
  codes <- sub(".* \\[([a-z0-9_]+)\\]$", "\\1", ends)
  if (length(codes) > 1L) codes[-1L] else codes
}

# The selections of `each()` in the table `s` of a dry run (`selections`, a
# row for each column that a selection considers), in the form of a case: one
# for each distinct `each()` of each entry, its entry from 0, its text, the
# columns that it selects in order, and each column that it leaves out with
# the reason.
corpus_selections <- function(s) {
  if (is.null(s)) {
    return(list())
  }
  at <- paste(s[["entry"]], s[["each"]], sep = "\r")
  lapply(unique(at), function(k) {
    i <- which(at == k)
    selected <- s[["selected"]][i]
    list(
      entry = s[["entry"]][[i[[1L]]]] - 1L,
      each = s[["each"]][[i[[1L]]]],
      selected = as.list(s[["column"]][i][selected]),
      left_out = lapply(i[!selected], function(j) {
        list(s[["column"]][[j]], s[["left_out"]][[j]])
      })
    )
  })
}

# The report of the runner `runner` of the host `R` over the operations `ops`
# (`conformance/hosts.json`): `start()` opens a case, which passes unless an
# expectation fails while it runs (`run()`), and `skip()` skips it with a
# reason. `close()` writes one line of JSON for each case to
# `target/conformance/R8/<name>.jsonl` and checks that the runner ran every
# case of `ops`, other than a case that the runner's `skips` lists, a case
# whose `requires` names facts of the host's `may_skip`, and a case whose
# texts are of another syntax than R's.
corpus_report <- function(name, ops, runner = "R8") {
  conformance <- dirname(corpus_dir("."))
  hosts <- r8_json_parse(paste(
    readLines(file.path(conformance, "hosts.json"), warn = FALSE),
    collapse = "\n"
  ))[["hosts"]][["R"]]
  held <- hosts[["runners"]][[runner]]
  missing <- setdiff(ops, unlist(held[["runs"]]))
  if (length(missing) > 0L) {
    stop("conformance/hosts.json: ", runner, " runs no ", missing[[1L]])
  }
  skips <- held[["skips"]]
  may_skip <- unlist(hosts[["may_skip"]])
  cases <- list()
  current <- NULL
  start <- function(suite, case) {
    key <- paste0(sub("[.]json$", "", suite), ":", case[["id"]])
    current <<- key
    cases[[key]] <<- list(
      suite = suite,
      id = case[["id"]],
      op = case[["op"]],
      status = "passed"
    )
    invisible(key)
  }
  skip <- function(reason) {
    cases[[current]][["status"]] <<- "skipped"
    cases[[current]][["reason"]] <<- reason
  }
  hash <- function(h) {
    cases[[current]][["hash"]] <<- h
  }
  fail <- function() {
    if (!is.null(current)) {
      cases[[current]][["status"]] <<- "failed"
    }
  }
  run <- function(expr) {
    withCallingHandlers(expr, expectation_failure = function(e) fail())
  }
  close <- function() {
    root <- dirname(conformance)
    out <- file.path(root, "target", "conformance", "R8")
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    writeLines(
      vapply(cases, corpus_json, "", USE.NAMES = FALSE),
      file.path(out, paste0(name, ".jsonl"))
    )
    problems <- character()
    areas <- list.dirs(conformance, full.names = FALSE, recursive = FALSE)
    for (area in setdiff(areas, "tools")) {
      for (file in list.files(file.path(conformance, area), "[.]json$")) {
        text <- paste(
          readLines(file.path(conformance, area, file), warn = FALSE),
          collapse = "\n"
        )
        # R holds no string with a NUL, which some suites of other
        # operations hold.
        suite <- tryCatch(r8_json_parse(text), error = function(e) NULL)
        if (is.null(suite)) {
          ran_here <- vapply(
            ops,
            function(op) {
              grepl(paste0("\"op\": *\"", op, "\""), text)
            },
            NA
          )
          if (any(ran_here)) {
            problems <- c(problems, paste(area, file, "does not read in R"))
          }
          next
        }
        for (case in suite[["cases"]]) {
          if (!case[["op"]] %in% ops) {
            next
          }
          key <- paste0(area, "/", sub("[.]json$", "", file), ":", case[["id"]])
          got <- cases[[key]]
          listed <- !is.null(skips[[key]])
          may <- length(case[["requires"]]) > 0L &&
            all(unlist(case[["requires"]]) %in% may_skip)
          # A host runs the texts of its own syntax alone.
          syntax <- case[["options"]][["syntax"]]
          may <- may || (!is.null(syntax) && !identical(syntax, "R"))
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
    }
    expect_identical(problems, character())
  }
  list(
    start = start,
    skip = skip,
    hash = hash,
    run = run,
    close = close,
    skip_listed = function() {
      reason <- skips[[current]]
      if (!is.null(reason)) {
        skip(reason)
      }
      !is.null(reason)
    }
  )
}

# The bytes of the base64 text `text` (RFC 4648, section 4).
corpus_bytes <- function(text) {
  alphabet <- c(LETTERS, letters, 0:9, "+", "/")
  sextets <- match(strsplit(sub("=+$", "", text), "")[[1L]], alphabet) - 1L
  bits <- as.vector(vapply(
    sextets,
    function(v) bitwAnd(bitwShiftR(v, 5:0), 1L),
    integer(6L)
  ))
  bits <- matrix(bits[seq_len(length(bits) %/% 8L * 8L)], nrow = 8L)
  as.raw(colSums(bits * 2L^(7:0)))
}

# A number, or an array of numbers and nulls, as doubles with `NA`.
conform_numbers <- function(x) {
  if (!is.list(x)) {
    return(as.double(x))
  }
  vapply(x, function(v) if (is.null(v)) NA_real_ else as.double(v), 0)
}

# `x` in the storage of a tag's `storage`, doubles when it is absent.
conform_storage <- function(x, storage) {
  if (identical(storage, "integers")) {
    storage.mode(x) <- "integer"
  }
  x
}

# The R object of a node of a case's input: a tagged node as its tag states it;
# an untagged number as a double, an array of scalars as an atomic vector, an
# object with `$length` as a data frame, and any other array or object as a
# list.
conform_object <- function(x) {
  if (is.null(x) || !is.list(x)) {
    return(if (is.numeric(x)) as.double(x) else x)
  }
  nm <- names(x)
  if (
    length(x) == 1L && !is.null(nm) && startsWith(nm, "$") && nm != "$length"
  ) {
    return(conform_tagged(nm, x[[1L]]))
  }
  if (!is.null(nm) && "$length" %in% nm) {
    columns <- lapply(x[setdiff(nm, "$length")], conform_object)
    return(structure(
      columns,
      class = "data.frame",
      row.names = .set_row_names(as.integer(x[["$length"]]))
    ))
  }
  items <- lapply(x, conform_object)
  if (!is.null(nm)) {
    return(items)
  }
  present <- !vapply(items, is.null, TRUE)
  scalar <- vapply(
    items,
    function(v) is.null(v) || (is.atomic(v) && length(v) == 1L),
    TRUE
  )
  kinds <- unique(vapply(items[present], typeof, ""))
  if (length(items) > 0L && all(scalar) && length(kinds) == 1L) {
    out <- vector(kinds, length(items))
    out[!present] <- NA
    out[present] <- unlist(items[present])
    return(out)
  }
  items
}

# The R object of a tagged node.
conform_tagged <- function(tag, b) {
  switch(
    tag,
    `$integer` = conform_storage(conform_numbers(b), "integers"),
    `$double` = conform_numbers(b),
    `$date` = structure(
      conform_storage(conform_numbers(b[["days"]]), b[["storage"]]),
      class = "Date"
    ),
    `$datetime` = structure(
      conform_storage(conform_numbers(b[["seconds"]]), b[["storage"]]),
      class = c("POSIXct", "POSIXt"),
      tzone = if (is.null(b[["zone"]])) "" else b[["zone"]]
    ),
    `$civil` = structure(
      conform_numbers(b[["micros"]]),
      class = "r8_civil_datetime"
    ),
    `$na` = if (is.null(b)) NA else rep(NA, length(b)),
    `$factor` = structure(
      conform_storage(conform_numbers(b[["codes"]]), "integers"),
      levels = as.character(unlist(b[["levels"]])),
      class = if (isTRUE(b[["ordered"]])) c("ordered", "factor") else "factor"
    ),
    `$character` = if (is.list(b)) {
      vapply(b, function(t) if (is.null(t)) NA_character_ else t, "")
    } else if (is.null(b)) {
      NA_character_
    } else {
      b
    },
    `$map` = conform_map(b),
    `$attributes` = conform_attributes(conform_object(b[["value"]]), b),
    `$table` = conform_table(conform_object(b[["value"]]), b),
    stop("no tag ", tag)
  )
}

# A map of `$map`: a named list, or a named vector of its storage.
conform_map <- function(b) {
  entries <- b[["entries"]]
  keys <- vapply(entries, function(e) e[[1L]], "")
  values <- lapply(entries, function(e) conform_object(e[[2L]]))
  storage <- b[["storage"]]
  # R holds a map of its own as a list.
  if (identical(storage, "list") || identical(storage, "map")) {
    return(stats::setNames(values, keys))
  }
  v <- unlist(values)
  if (storage %in% c("integers", "doubles")) {
    v <- conform_storage(as.double(v), storage)
  }
  stats::setNames(v, keys)
}

# `v` with the attributes of `$attributes`: the names of its elements; a class
# before its own, which makes it another kind of object; or an attribute that
# holds its name.
conform_attributes <- function(v, b) {
  for (a in b[["attributes"]]) {
    name <- a[["name"]]
    if (!is.null(a[["of"]])) {
      stop("the runner of `conform` sets no attribute of an attribute")
    }
    if (identical(name, "names")) {
      names(v) <- paste0("n", seq_along(v))
    } else if (identical(name, "class")) {
      class(v) <- c("r8_conform_other", class(v))
    } else {
      attr(v, name) <- name
    }
  }
  v
}

# The data frame `df` in the table form of `$table`.
conform_table <- function(df, b) {
  dropped <- b[["dropped"]]
  part <- function(k) {
    for (d in dropped) {
      if (!is.null(d[[k]])) {
        return(as.character(unlist(d[[k]])))
      }
    }
    NULL
  }
  groups_attr <- function(keys) {
    g <- if (length(keys) > 0L) unique(df[keys]) else df[0L]
    rows <- if (length(keys) > 0L) {
      lapply(seq_len(nrow(g)), function(i) {
        which(Reduce(`&`, Map(function(k) df[[k]] == g[[k]][[i]], keys)))
      })
    } else {
      list(seq_len(nrow(df)))
    }
    n <- length(rows)
    structure(
      c(unclass(g), list(.rows = rows)),
      class = c("tbl_df", "tbl", "data.frame"),
      row.names = .set_row_names(n)
    )
  }
  tbl <- c("tbl_df", "tbl", "data.frame")
  switch(
    b[["form"]],
    tibble = structure(df, class = tbl),
    `grouped tibble` = structure(
      df,
      class = c("grouped_df", tbl),
      groups = groups_attr(part("groups"))
    ),
    `rowwise tibble` = structure(
      df,
      class = c("rowwise_df", tbl),
      groups = groups_attr(character())
    ),
    data.table = {
      key <- part("key")
      out <- structure(df, class = c("data.table", "data.frame"))
      if (!is.null(key)) {
        attr(out, "sorted") <- key
      }
      out
    },
    stop("the runner of `conform` has no table form ", b[["form"]])
  )
}

# The JSON text of a value that `r8_json_parse()` gives: a named list as an
# object, an unnamed one as an array, `NULL` as null.
corpus_json <- function(x) {
  if (is.null(x)) {
    return("null")
  }
  if (is.list(x)) {
    parts <- vapply(x, corpus_json, "")
    if (is.null(names(x))) {
      return(paste0("[", paste(parts, collapse = ","), "]"))
    }
    keys <- vapply(names(x), function(k) corpus_json(k), "")
    return(paste0("{", paste(keys, parts, sep = ":", collapse = ","), "}"))
  }
  if (is.character(x)) {
    return(paste0(
      "\"",
      gsub("\"", "\\\\\"", gsub("\\\\", "\\\\\\\\", x)),
      "\""
    ))
  }
  if (is.logical(x)) {
    return(if (x) "true" else "false")
  }
  if (is.double(x) && x == 0 && 1 / x < 0) {
    return("-0.0")
  }
  format(x, digits = 17L, scientific = FALSE)
}

# A cell of a column as text, for the comparison of a result with a case's
# expectation: `NULL` as `NA`, a number by its value, so that 2 and 2.0, and
# 0 and -0, are one cell.
cell_text <- function(v) {
  if (is.null(v)) {
    return(NA_character_)
  }
  if (is.numeric(v)) {
    return(format(as.double(v), digits = 17L))
  }
  as.character(v)
}


# The types `x` that the corpus states in the host-neutral syntax, as R writes
# them: a missing value is `NA`, where the corpus states `missing`.
r_types <- function(x) {
  x[] <- gsub("(?<=or )missing(?=$|[,)])", "NA", x, perl = TRUE)
  x
}
