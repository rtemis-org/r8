# test-820-descriptor.R
# ::R8::
# 2026- EDG rtemis.org

# A table's descriptor: `r8write_table(descriptor = TRUE)` writes it under the
# key `r8` of a Parquet file and beside a CSV or TSV file, as `<file>.r8h`, and
# `r8read_table()` reads the value it describes, identical to the value
# written; cells other than those it describes, and an option of a read of the
# cells, are refused.

refused <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# A raven of every column kind, open factors and date-times of a zone among
# them.
every_kind <- function() {
  ny <- "2024-01-01 10:00:00"
  r8to_raven(
    data.frame(
      int = c(1L, NA, -3L),
      dbl = c(1.5, NA, NaN),
      edge = c(1e300, Inf, -Inf),
      txt = c("b", NA, "\u00e9t\u00e9"),
      empty = c("", "NA", NA),
      lgl = c(TRUE, NA, FALSE),
      fct = factor(c("x", NA, "y"), levels = c("y", "x", "z")),
      ord = factor(c("lo", "hi", NA), levels = c("lo", "hi"), ordered = TRUE),
      day = as.Date(c("2024-01-01", NA, "1969-12-31")),
      utc = as.POSIXct(c(ny, NA, "2020-06-01 00:00:01"), tz = "UTC"),
      blank = .POSIXct(c(1, NA, 3.5), tz = ""),
      tokyo = as.POSIXct(c(ny, NA, ny), tz = "Asia/Tokyo"),
      civil = r8as_civil(c(ny, NA, "1900-02-28 23:59:59.25")),
      open = factor(c("chr2", "chr1", NA), levels = c("chr1", "chr2", "chrX")),
      stringsAsFactors = FALSE
    ),
    types = list(
      tokyo = type_posixct_open(allow_missing = TRUE),
      open = type_factor_open(allow_missing = TRUE)
    )
  )
}

visits_type <- function() {
  new_table_type(
    "Visits",
    columns = list(
      id = column(type_integer(), unique = TRUE),
      weight = column(
        type_double(min = 0, allow_missing = TRUE),
        unit = "kg",
        description = "The weight at the visit."
      ),
      site = type_factor_open(),
      seen = type_posixct_open(allow_missing = TRUE)
    ),
    rules = list(light = rule(weight < 500))
  )
}

visits <- function(Visits) {
  Visits(
    id = 1:3,
    weight = c(71.5, NA, 64),
    site = factor(
      c("north", "south", "north"),
      levels = c("north", "south", "east")
    ),
    seen = as.POSIXct(
      c("2024-03-01 09:00:00", NA, "2024-03-02 17:30:00"),
      tz = "Europe/Paris"
    )
  )
}

written <- function(x, ext, env = parent.frame()) {
  file <- tempfile(fileext = ext)
  do.call(
    on.exit,
    list(call("unlink", c(file, paste0(file, ".r8h"))), add = TRUE),
    envir = env
  )
  expect_identical(
    r8write_table(x, file, descriptor = TRUE, verbosity = 0L),
    file
  )
  file
}

test_that("a value written with its descriptor reads back identical, in each format", {
  Visits <- visits_type()
  for (x in list(every_kind(), visits(Visits))) {
    for (ext in c(".csv", ".tsv", ".parquet")) {
      f <- written(x, ext)
      expect_identical(file.exists(paste0(f, ".r8h")), ext != ".parquet")
      by <- if (ext == ".parquet") {
        "with the column types stored in the file"
      } else {
        paste0("with the column types of ", basename(f), ".r8h")
      }
      expect_message(y <- r8read_table(f), by, fixed = TRUE)
      expect_identical(y, x, info = ext)
      expect_identical(r8hash(y), r8hash(x), info = ext)
    }
  }
})

test_that("a read without the descriptor reads the cells alone", {
  x <- visits(visits_type())
  f <- written(x, ".csv")
  expect_message(y <- r8read_table(f, descriptor = FALSE), "as a raven")
  expect_s3_class(y, "R8::Raven")
  expect_identical(y[["id"]], x[["id"]])
  expect_type(y[["site"]], "character")
  expect_message(
    z <- r8read_table(f, type = visits_type(), descriptor = FALSE),
    "::Visits: 3 rows",
    fixed = TRUE
  )
  expect_identical(z[["weight"]], x[["weight"]])
})

test_that("a descriptor elsewhere is read from its path", {
  x <- every_kind()
  f <- written(x, ".csv")
  elsewhere <- tempfile(fileext = ".r8h")
  on.exit(unlink(elsewhere), add = TRUE)
  file.rename(paste0(f, ".r8h"), elsewhere)
  expect_message(y <- r8read_table(f), "as a raven: 3 rows", fixed = TRUE)
  expect_false(identical(y, x))
  expect_message(
    y <- r8read_table(f, descriptor = elsewhere),
    paste0("with the column types of ", basename(elsewhere)),
    fixed = TRUE
  )
  expect_identical(y, x)
  e <- refused(r8read_table(f, descriptor = 1), "descriptor_invalid")
  expect_s3_class(e, "r8_argument_error")
  refused(r8read_table(f, descriptor = NA), "descriptor_invalid")
  refused(
    r8read_table(f, descriptor = tempfile(fileext = ".r8h")),
    "file_missing"
  )
})

test_that("cells other than those that the descriptor describes are refused, by column", {
  x <- every_kind()
  f <- written(x, ".csv")
  lines <- readLines(f, encoding = "UTF-8")
  edit <- function(lines) {
    con <- file(f, "wb")
    writeLines(enc2utf8(lines), con, useBytes = TRUE)
    close(con)
  }
  edit(sub("^1,1.5,", "1,2.5,", lines))
  e <- refused(r8read_table(f), "descriptor_cells")
  expect_s3_class(e, "r8_file_error")
  expect_match(conditionMessage(e), "in the column `dbl`", fixed = TRUE)
  expect_match(conditionMessage(e), "descriptor = FALSE", fixed = TRUE)
  edit(lines[-2L])
  refused(r8read_table(f), "descriptor_rows")
  edit(c(lines, lines[[2L]]))
  refused(r8read_table(f), "descriptor_rows")
  edit(sub("^int,", "id,", lines))
  refused(r8read_table(f), "descriptor_columns")
  # A cell that does not read as its column's type differs too.
  edit(sub("^1,", "one,", lines))
  e <- refused(r8read_table(f), "descriptor_cells")
  expect_match(conditionMessage(e), "in the column `int`", fixed = TRUE)
  # A label that the levels of a factor lack.
  edit(sub(",x,lo,", ",w,lo,", lines, fixed = TRUE))
  e <- refused(r8read_table(f), "descriptor_cells")
  expect_match(conditionMessage(e), "in the column `fct`", fixed = TRUE)
  # Each column whose cells differ is named, a date-time among them.
  edit(sub("^1,1.5,", "2,2.5,", lines))
  e <- refused(r8read_table(f), "descriptor_cells")
  expect_match(
    conditionMessage(e),
    "the columns `int` and `dbl`",
    fixed = TRUE
  )
  edit(sub("10:00:00", "10:00:01", lines, fixed = TRUE))
  e <- refused(r8read_table(f), "descriptor_cells")
  expect_match(conditionMessage(e), "in the column `utc`", fixed = TRUE)
  # An open factor's label that the descriptor lacks, and another of its levels.
  for (label in c("chr9", "chrX")) {
    edit(sub("chr2", label, lines, fixed = TRUE))
    e <- refused(r8read_table(f), "descriptor_cells")
    expect_match(conditionMessage(e), "in the column `open`", fixed = TRUE)
  }
  # The columns in another order, one of them missing, and one more.
  edit(sub("^([^,]*),([^,]*),", "\\2,\\1,", lines))
  refused(r8read_table(f), "descriptor_columns")
  edit(sub("^[^,]*,", "", lines))
  refused(r8read_table(f), "descriptor_columns")
  edit(paste0(lines, c(",more", rep(",1", length(lines) - 1L))))
  refused(r8read_table(f), "descriptor_columns")
  edit(lines)
  expect_identical(r8read_table(f, verbosity = 0L), x)
})

# The cells of these cases are read by the crate's runner alone, since R reads the
# descriptor of a file.
test_that("a file beside a damaged descriptor of the corpus is refused with the code of its case", {
  dir <- corpus_dir("r8d")
  skip_if(is.null(dir), "the conformance corpus is not in a source package")
  f <- tempfile(fileext = ".csv")
  beside <- paste0(f, ".r8h")
  on.exit(unlink(c(f, beside)), add = TRUE)
  writeLines(c("id", "1"), f)
  of_cells <- c("descriptor_rows", "descriptor_columns", "descriptor_cells")
  n <- 0L
  for (case in corpus_suites(dir)[["descriptor.json"]][["cases"]]) {
    code <- case[["expect"]][["refused"]]
    if (
      !identical(case[["op"]], "descriptor_read") ||
        is.null(code) ||
        code %in% of_cells
    ) {
      next
    }
    writeBin(corpus_bytes(case[["input"]][["bytes"]]), beside)
    e <- refused(r8read_table(f), code)
    expect_s3_class(e, "r8_file_error")
    expect_match(
      conditionMessage(e),
      paste0("`", basename(beside), "`"),
      fixed = TRUE,
      info = case[["id"]]
    )
    n <- n + 1L
  }
  expect_gte(n, 14L)
})

test_that("a read by a descriptor refuses each option of a read of the cells, and another type", {
  x <- visits(visits_type())
  f <- written(x, ".csv")
  options <- list(
    infer_types = "strict",
    missing_strings = "",
    missing_strings_in = list(id = "-99"),
    missing_if_quoted = TRUE,
    recode_in = list(id = c(a = 1L)),
    limits = limits(below = 0.5),
    limits_in = list(weight = limits(above = 1)),
    categorical_text_max_levels = 10L,
    categorical_integer_max_levels = 10L,
    keep_text_in = "weight",
    delimiter = ",",
    encoding = "UTF-8",
    time_zone = "UTC"
  )
  for (arg in names(options)) {
    e <- refused(
      do.call(r8read_table, c(list(f), options[arg])),
      "descriptor_option"
    )
    expect_s3_class(e, "r8_argument_error")
    expect_match(conditionMessage(e), paste0("`", arg, "`"), fixed = TRUE)
    expect_match(
      conditionMessage(e),
      paste0(
        "has no effect where `",
        f,
        "` is read with its descriptor `",
        basename(f),
        ".r8h`"
      ),
      fixed = TRUE
    )
    # An option given as its default is given, but for `NULL`, which leaves it out.
    default <- formals(r8read_table)[arg]
    if (is.null(default[[1L]])) {
      y <- do.call(r8read_table, c(list(f), default, verbosity = 0L))
      expect_identical(y, x)
    } else {
      refused(
        do.call(r8read_table, c(list(f), default)),
        "descriptor_option"
      )
    }
  }
  e <- refused(
    r8read_table(f, type = type_table(open = TRUE)),
    "descriptor_type"
  )
  expect_s3_class(e, "r8_argument_error")
  expect_match(
    conditionMessage(e),
    "Received: a type_table()",
    fixed = TRUE
  )
  expect_message(
    y <- r8read_table(f, type = visits_type()),
    "::Visits with the column types of",
    fixed = TRUE
  )
  expect_identical(y, x)
  p <- written(x, ".parquet")
  e <- refused(r8read_table(p, infer_types = "none"), "descriptor_option")
  expect_match(
    conditionMessage(e),
    "the descriptor stored in the file",
    fixed = TRUE
  )
})

test_that("a read of some columns by a descriptor is a selection of its table", {
  x <- visits(visits_type())
  every <- names(x)
  for (ext in c(".csv", ".parquet")) {
    p <- written(x, ext)
    for (asked in list(every[[2L]], rev(every[1:2]), rev(every))) {
      y <- r8read_table(p, columns = asked, verbosity = 0L)
      expect_identical(y, r8select(x, asked, verbosity = 0L))
    }
    # The type and the rules that it leaves are stated, as `r8select()` does.
    expect_message(
      suppressMessages(
        r8read_table(p, columns = every[[2L]]),
        classes = "r8_progress"
      ),
      class = "r8_info_type_changed"
    )
  }
})

test_that("a write of a descriptor takes the delimiter of its format", {
  f <- tempfile(fileext = ".csv")
  e <- refused(
    r8write_table(every_kind(), f, delimiter = ";", descriptor = TRUE),
    "descriptor_delimiter"
  )
  expect_s3_class(e, "r8_argument_error")
  expect_false(file.exists(f))
  refused(
    r8write_table(every_kind(), f, descriptor = NA),
    "value_problems_argument"
  )
})

test_that("a write without a descriptor keeps the descriptor beside the file, and says so", {
  x <- every_kind()
  f <- written(x, ".csv")
  m <- capture_messages(r8write_table(x, f, overwrite = TRUE))
  expect_length(m, 2L)
  expect_match(m[[1L]], paste0("to ", f, " (csv, "), fixed = TRUE)
  expect_identical(
    m[[2L]],
    paste0(
      sprintf(
        "The descriptor `%s.r8h` (the column types that an earlier write wrote) is kept beside `%s`: ",
        f,
        f
      ),
      sprintf(
        "a read of `%s` takes it, and refuses cells other than those it ",
        f
      ),
      "describes. [descriptor_kept]\n",
      # The path as a string of R code, whose backslashes on Windows are escaped.
      sprintf(
        "  Suggestion: r8write_table(x, %s, descriptor = TRUE, ",
        encodeString(f, quote = "\"")
      ),
      "overwrite = TRUE) writes the descriptor of these cells;\n",
      sprintf("              remove `%s.r8h`\n", f)
    )
  )
  m <- capture_messages(
    r8write_table(x, f, descriptor = TRUE, overwrite = TRUE)
  )
  expect_length(m, 1L)
  p <- written(x, ".parquet")
  m <- capture_messages(r8write_table(x, p, overwrite = TRUE))
  expect_length(m, 1L)
  expect_match(m, paste0("to ", p, " (parquet, "), fixed = TRUE)
})

test_that("the message of a descriptor that a write keeps prints once in a command, under a progress hook too", {
  x <- every_kind()
  f <- written(x, ".csv")
  again <- function() {
    out <- printed(
      for (i in 1:3) {
        r8write_table(x, f, overwrite = TRUE)
      }
    )
    sum(grepl("[descriptor_kept]", out, fixed = TRUE))
  }
  further <- paste0(
    "`r8write_table()` kept an earlier descriptor beside the file that it ",
    "wrote in 2 further calls. [descriptor_kept_repeated]\n"
  )
  command_end()
  expect_identical(again(), 1L)
  expect_identical(command_end(), further)
  events <- list()
  hook <- list(message = function(event) {
    events[[length(events) + 1L]] <<- event
  })
  with_opts(list(r8.progress = hook), {
    expect_identical(again(), 1L)
    expect_identical(command_end(), further)
  })
  # The hook takes the lines of the writes alone.
  texts <- vapply(events, `[[`, "", "text")
  expect_identical(startsWith(texts, "Wrote "), rep(TRUE, 3L))
})

test_that("each line of a read, a write, and an inference is a condition with its code", {
  f <- tempfile(fileext = ".csv")
  r8h <- paste0(f, ".r8h")
  on.exit(unlink(c(f, r8h)), add = TRUE)
  texts <- Raven(id = c("1", "2"), at = c("2026-01-01", "2026-01-02"))
  # The conditions that `expr` signals, none of which prints.
  said <- function(expr) {
    seen <- list()
    withCallingHandlers(
      expr,
      condition = function(cnd) {
        seen[[length(seen) + 1L]] <<- cnd
        tryInvokeRestart("muffleMessage")
      }
    )
    seen
  }
  calls <- function(verbosity) {
    r8write_table(
      texts,
      f,
      descriptor = TRUE,
      overwrite = TRUE,
      verbosity = verbosity
    )
    r8write_table(texts, f, overwrite = TRUE, verbosity = verbosity)
    r8read_table(f, descriptor = FALSE, verbosity = verbosity)
    r8set_types(texts, infer_types = "strict", verbosity = verbosity)
  }
  seen <- said(calls(1L))
  codes <- vapply(seen, `[[`, "", "code")
  expect_identical(
    codes,
    c(
      "file_written",
      "file_written",
      "descriptor_kept",
      "file_read",
      "types_inferred"
    )
  )
  # The descriptor that the second write keeps is a cost, and no progress.
  expect_s3_class(seen[[3L]], "r8_cost")
  expect_false(inherits(seen[[3L]], "r8_progress"))
  for (cnd in seen[-3L]) {
    expect_s3_class(
      cnd,
      c(
        paste0("r8_info_", cnd[["code"]]),
        "r8_progress",
        "r8_info",
        "message",
        "condition"
      ),
      exact = TRUE
    )
    # The line holds its text, and no code.
    text <- conditionMessage(cnd)
    expect_match(text, cnd[["headline"]], fixed = TRUE)
    expect_no_match(text, paste0("[", cnd[["code"]], "]"), fixed = TRUE)
  }
  expect_identical(
    vapply(seen, `[[`, "", "function_name"),
    paste0("R8::", c(rep("write_table", 3L), "read_table", "set_types"))
  )
  # At verbosity 0, no handler sees a condition.
  expect_length(said(calls(0L)), 0L)
})

test_that("a write with a descriptor refuses a .r8h file that exists, and replaces both files with overwrite = TRUE", {
  x <- every_kind()
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  files <- function() list.files(dir, all.files = TRUE, no.. = TRUE)
  f <- file.path(dir, "v.csv")
  r8h <- paste0(f, ".r8h")
  # The `.r8h` file alone exists: nothing is written.
  writeLines("before", r8h)
  e <- refused(
    r8write_table(x, f, descriptor = TRUE, verbosity = 0L),
    "file_exists"
  )
  expect_s3_class(e, "r8_file_error")
  expect_identical(
    conditionMessage(e),
    paste0(
      "`",
      r8h,
      "` exists, and a write without `overwrite` leaves it as it is. [file_exists]\n",
      "  Suggestion: repeat the call with `overwrite = TRUE` to replace the file"
    )
  )
  expect_identical(files(), "v.csv.r8h")
  expect_identical(readLines(r8h), "before")
  # Both exist: the refusal names each.
  writeLines("before", f)
  e <- refused(
    r8write_table(x, f, descriptor = TRUE, verbosity = 0L),
    "file_exists"
  )
  expect_identical(
    conditionMessage(e),
    paste0(
      "`",
      f,
      "` and `",
      r8h,
      "` exist, and a write without `overwrite` leaves them as they are. [file_exists]\n",
      "  Suggestion: repeat the call with `overwrite = TRUE` to replace the files"
    )
  )
  expect_identical(readLines(f), "before")
  # With overwrite = TRUE, both are replaced, and the message names both.
  m <- expect_message(
    r8write_table(x, f, descriptor = TRUE, overwrite = TRUE),
    "Wrote "
  )
  expect_match(
    conditionMessage(m),
    paste0(
      "Wrote 3 rows \u00d7 ",
      ncol(x),
      " columns to ",
      f,
      " (csv, ",
      file.size(f),
      " B), and its descriptor to ",
      r8h,
      " (",
      file.size(r8h),
      " B)."
    ),
    fixed = TRUE
  )
  expect_identical(files(), c("v.csv", "v.csv.r8h"))
  expect_identical(r8read_table(f, verbosity = 0L), x)
  # A Parquet file holds its descriptor; a `.r8h` file beside it is no target.
  p <- file.path(dir, "v.parquet")
  writeLines("before", paste0(p, ".r8h"))
  m <- expect_message(r8write_table(x, p, descriptor = TRUE), "Wrote ")
  expect_match(
    conditionMessage(m),
    paste0("to ", p, " (parquet, "),
    fixed = TRUE
  )
  expect_match(
    conditionMessage(m),
    "), with its descriptor stored in the file.",
    fixed = TRUE
  )
  expect_identical(readLines(paste0(p, ".r8h")), "before")
})

test_that("a large key of a Parquet file is stated, with the columns whose levels make it large", {
  n <- 90000L
  labels <- sprintf("level-%06d", seq_len(n))
  x <- r8to_raven(
    data.frame(id = seq_len(n), label = factor(labels, levels = labels)),
    types = list(label = type_factor_open())
  )
  p <- tempfile(fileext = ".parquet")
  on.exit(unlink(p), add = TRUE)
  large <- NULL
  m <- capture_messages(withCallingHandlers(
    r8write_table(x, p, descriptor = TRUE),
    r8_cost = function(c) large <<- c
  ))
  expect_length(m, 2L)
  expect_match(m[[1L]], "with its descriptor stored in the file", fixed = TRUE)
  expect_s3_class(large, "r8_info_descriptor_large")
  expect_identical(large[["function_name"]], "R8::write_table")
  expect_match(
    m[[2L]],
    paste0(
      "the levels of `label` hold [0-9.]+ MiB: every reader of a Parquet file ",
      "reads its key-value metadata when it opens the file\\. ",
      "\\[descriptor_large\\]\n  Suggestion: type_character\\(\\) holds `label` as text"
    )
  )
  expect_identical(r8read_table(p, verbosity = 0L), x)
  expect_no_condition(
    r8write_table(x, p, descriptor = TRUE, overwrite = TRUE, verbosity = 0L),
    class = "r8_cost"
  )
})

scenario(
  "C15",
  "a CSV or Parquet file written under an earlier declaration reads as a value made under it",
  situation = "A user writes a value of a table type with `r8write_table(descriptor = TRUE)`; the package then adds a column to the type, and the user reads the file.",
  risk = "The read is refused as a fault of `r8read_table()`, or a value without the new column passes as one of the new type.",
  result = "The value is made under the declaration that the descriptor holds, as `r8read()` gives that of a `.r8d` file, and the message of the read says so: `r8update()` converts it where a value may lack the new column, and is refused where the new column is required.",
  code = {
    declare_visits <- function(extra) {
      declare_in("table_later", {
        new_table_type(
          "Visits",
          columns = c(list(id = type_integer()), extra)
        )
      })
    }
    Visits <- declare_visits(list())
    x <- Visits(id = 1:2)
    files <- tempfile(fileext = c(".csv", ".parquet", ".r8d"))
    on.exit(unlink(c(files, paste0(files, ".r8h"))), add = TRUE)
    r8write_table(x, files[[1L]], descriptor = TRUE, verbosity = 0L)
    r8write_table(x, files[[2L]], descriptor = TRUE, verbosity = 0L)
    r8write(x, files[[3L]], verbosity = 0L)
    Later <- declare_visits(list(
      arm = column(type_character(allow_missing = TRUE), required = FALSE)
    ))
    held <- r8read(files[[3L]], verbosity = 0L)
    for (file in files[1:2]) {
      expect_message(
        v <- r8read_table(file),
        "the declaration in this session has the optional column `arm`, and the other has not; r8update() converts it to the declaration in this session",
        fixed = TRUE
      )
      expect_identical(v[["id"]], held[["id"]])
      expect_identical(r8update(v), Later(id = 1:2))
      # The type of the session is another declaration than the descriptor's.
      refused(r8read_table(file, type = Later), "descriptor_type")
    }
    declare_visits(list(arm = type_character(allow_missing = TRUE)))
    for (file in files[1:2]) {
      expect_message(
        v <- r8read_table(file),
        "it lacks a required column, so r8update() does not convert it",
        fixed = TRUE
      )
      refused(r8update(v), "update_refused")
    }
  }
)

scenario(
  "F74",
  "a table file whose descriptor is damaged or empty is refused",
  situation = "A transfer changes a byte of a `.r8h` file, cuts it short, or leaves it empty, or a tool writes another text under the key `r8` of a Parquet file, and a user reads the table.",
  risk = "The read gives the cells under another declaration, or without their types and rules, and says nothing.",
  result = "Every damaged byte, every cut, and an empty descriptor are refused with an error of the class `r8_file_error`; `descriptor = FALSE` reads the cells alone.",
  code = {
    Visits <- visits_type()
    csv <- written(visits(Visits), ".csv")
    beside <- paste0(csv, ".r8h")
    whole <- readBin(beside, "raw", file.size(beside))
    read <- function(bytes) {
      writeBin(bytes, beside)
      tryCatch(
        {
          r8read_table(csv, verbosity = 0L)
          "read"
        },
        r8_file_error = function(e) "refused"
      )
    }
    expect_identical(read(whole), "read")
    at <- unique(round(seq(1, length(whole), length.out = 60L)))
    for (i in at) {
      bytes <- whole
      bytes[[i]] <- xor(bytes[[i]], as.raw(0x10))
      expect_identical(read(bytes), "refused", label = paste("byte", i))
      expect_identical(
        read(whole[seq_len(i - 1L)]),
        "refused",
        label = paste("a cut before byte", i)
      )
    }
    # The last cut of the loop leaves the descriptor without its last byte.
    e <- expect_error(r8read_table(csv), class = "r8_file_error")
    expect_match(conditionMessage(e), basename(beside), fixed = TRUE)
    # The key `r8` of a Parquet file, whose text is another one of its length.
    parquet <- written(visits(Visits), ".parquet")
    bytes <- readBin(parquet, "raw", file.size(parquet))
    key <- .descriptor(visits(Visits), parquet, key = TRUE)[["key"]]
    at <- grepRaw(charToRaw(key), bytes, fixed = TRUE)
    expect_length(at, 1L)
    bytes[at + 0:3] <- charToRaw("AAAA")
    writeBin(bytes, parquet)
    e <- expect_error(r8read_table(parquet), class = "r8_file_error")
    expect_match(conditionMessage(e), "the key `r8`", fixed = TRUE)
    for (file in c(csv, parquet)) {
      x <- r8read_table(file, descriptor = FALSE, verbosity = 0L)
      expect_s3_class(x, "R8::Raven")
      expect_identical(nrow(x), 3L)
    }
  }
)
