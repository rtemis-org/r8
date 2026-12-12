# test-112-memory.R
# ::R8.io::
# 2026- EDG rtemis.org

# The memory of a read: each read states the memory it needs, from the file's
# size and metadata, from the rows that the line ends bound, and from the
# vectors of the result, and is refused with `read_memory` above the setting
# `memory_limit`; above half of it, the read signals `memory_share`.
# spec: R8/io#memory

# `expr` under the setting `memory_limit` of `limit` bytes.
with_limit <- function(limit, expr) {
  op <- options(r8.memory_limit = limit)
  on.exit(options(op))
  expr
}

# A temporary working directory of the calling test, removed with it.
in_temporary_dir <- function(env = parent.frame()) {
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  do.call(
    on.exit,
    list(
      bquote({
        setwd(.(old))
        unlink(.(dir), recursive = TRUE)
      }),
      add = TRUE
    ),
    envir = env
  )
}

# The conditions that `expr` signals, its messages muffled.
conditions_of <- function(expr) {
  seen <- list()
  withCallingHandlers(expr, condition = function(c) {
    seen[[length(seen) + 1L]] <<- c
    if (inherits(c, "message")) {
      invokeRestart("muffleMessage")
    }
  })
  seen
}

# The bytes that the refusal `e` states the read needs.
need_in <- function(e) {
  hit <- regmatches(
    conditionMessage(e),
    regexec("needs about ([0-9.]+) (B|KiB|MiB|GiB)", conditionMessage(e))
  )[[1L]]
  unit <- c(B = 1, KiB = 1024, MiB = 1024^2, GiB = 1024^3)
  as.numeric(hit[[2L]]) * unit[[hit[[3L]]]]
}

# The smallest setting `memory_limit` that admits `call()`, a function of no
# arguments that reads a file of a few bytes: each refusal states the need of
# one check, exactly in bytes, which the next limit admits.
admitting <- function(call) {
  limit <- 1
  repeat {
    e <- with_limit(
      limit,
      tryCatch(conditions_of(call()), r8_error_read_memory = identity)
    )
    if (!inherits(e, "r8_error_read_memory")) {
      return(limit)
    }
    limit <- need_in(e)
  }
}

# At the limit that admits `call()` the call signals `memory_share`, and none
# at verbosity 0; one byte below it, the call is refused with `read_memory`,
# which names `named` as the call gave it.
expect_memory_checked <- function(call, quiet, named) {
  limit <- admitting(call)
  with_limit(limit, {
    seen <- conditions_of(call())
    share <- Filter(function(c) inherits(c, "r8_info_memory_share"), seen)
    expect_length(share, 1L)
    expect_s3_class(share[[1L]], "r8_cost")
    expect_match(
      conditionMessage(share[[1L]]),
      "of the [0-9]+ B that the setting \"memory_limit\" states"
    )
    seen <- conditions_of(quiet())
    expect_false(any(vapply(seen, inherits, NA, "r8_info_memory_share")))
  })
  with_limit(limit - 1, {
    e <- expect_error(call(), class = "r8_error_read_memory")
    expect_s3_class(e, "r8_value_error")
    expect_match(
      conditionMessage(e),
      paste0("The read of `", named, "` needs about "),
      fixed = TRUE
    )
    expect_match(
      conditionMessage(e),
      "r8setting(key = \"memory_limit\") lists its sources",
      fixed = TRUE
    )
  })
}

test_that("a read of a text file is checked before its text, its columns, and its result", {
  in_temporary_dir()
  writeLines(c("id,lab,site", "1,0.4,x", "2,<0.1,y", "3,12,z"), "x.csv")
  expect_memory_checked(
    function() r8read_table("x.csv"),
    function() r8read_table("x.csv", verbosity = 0L),
    "x.csv"
  )
  # The first check, before the text is loaded, states the text of the file.
  e <- with_limit(
    1,
    expect_error(r8read_table("x.csv"), class = "r8_error_read_memory")
  )
  expect_match(
    conditionMessage(e),
    "for the text of the file; the file `x.csv`\n",
    fixed = TRUE
  )
  # The check of the result states the vectors and the strings of the result.
  limit <- admitting(function() r8read_table("x.csv"))
  e <- with_limit(
    limit - 1,
    expect_error(r8read_table("x.csv"), class = "r8_error_read_memory")
  )
  expect_match(
    conditionMessage(e),
    "for the strings of the result",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(e),
    "the file `x.csv` of at most 3 rows and 3 columns",
    fixed = TRUE
  )
})

test_that("a read of a Parquet file states its need from the metadata", {
  in_temporary_dir()
  r8write_table(
    R8::Raven(id = 1:3, lab = c(0.4, 0.05, 12)),
    "x.parquet",
    verbosity = 0L
  )
  expect_memory_checked(
    function() r8read_table("x.parquet"),
    function() r8read_table("x.parquet", verbosity = 0L),
    "x.parquet"
  )
  e <- with_limit(
    1,
    expect_error(r8read_table("x.parquet"), class = "r8_error_read_memory")
  )
  expect_match(
    conditionMessage(e),
    "for the stored cells; the file `x.parquet` of at most 3 rows and 2 columns",
    fixed = TRUE
  )
})

test_that("the check of a file and the inference of a table are checked as reads", {
  in_temporary_dir()
  writeLines(c("id,lab", "1,0.4", "2,<0.1"), "x.csv")
  Lab <- R8::type_table(
    columns = list(id = R8::type_integer(), lab = R8::type_double()),
    open = TRUE
  )
  expect_memory_checked(
    function() r8check_file("x.csv", Lab),
    function() r8check_file("x.csv", Lab, verbosity = 0L),
    "x.csv"
  )
  x <- R8::r8to_raven(data.frame(id = c("1", "2"), lab = c("0.4", "<0.1")))
  expect_memory_checked(
    function() r8infer(x),
    function() r8infer(x, verbosity = 0L),
    "x"
  )
  expect_memory_checked(
    function() r8set_types(x, types = list(id = R8::type_integer())),
    function() {
      r8set_types(x, types = list(id = R8::type_integer()), verbosity = 0L)
    },
    "x"
  )
  # A table states its rows, which the read counts exactly.
  e <- with_limit(
    1,
    expect_error(r8infer(x), class = "r8_error_read_memory")
  )
  expect_match(
    conditionMessage(e),
    "the table `x` of 2 rows and 2 columns",
    fixed = TRUE
  )
})
