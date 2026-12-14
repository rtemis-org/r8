# test-197-grouping-memory.R
# ::R8::
# 2026- EDG rtemis.org

# The memory of a grouping of rows by key columns: r8summarize(), r8map(), and
# r8set() with `by`, and r8pivot(), admit the arrays that the rows bound before
# the grouping, then the index of the groups as the grouping allocates it,
# within the setting `memory_limit`. The index of one key of integers is a
# direct index of its range, admitted once the pass of its bounds gives the
# width; the keys of several columns refine a direct index of the groups so
# far times the places of each key; a key of texts is a hash, admitted before
# each growth. A need above the limit is the refusal of the call's function,
# and a need above half the limit runs with the message `memory_share`.
# spec: R8/reshape#memory

refuses <- function(expr, code) {
  expect_error(expr, class = paste0("r8_error_", code))
}

# Four rows whose key `id` spans 1 to 100,000: a direct index of 100,001
# places, each a count and a first row of 4 bytes.
wide_ids <- function() {
  Raven(id = c(1L, 100000L, 5L, 1L), v = c(1, 2, 3, 4))
}

test_that("a summary by one key of integers admits the direct index of the key's range once its bounds are read, and is refused above the limit", {
  x <- wide_ids()
  call <- function() {
    r8summarize(x, calcs(m = mean(v)), by = "id", verbosity = 0L)
  }
  with_opts(list(r8.memory_limit = 100000), {
    e <- refuses(call(), "summarize_memory")
    refuses(
      r8explain(r8summarize(x, calcs(m = mean(v)), by = "id")),
      "summarize_memory"
    )
  })
  msg <- conditionMessage(e)
  for (part in c(
    "The summary needs about 781 KiB of memory, more than the 97.7 KiB that the setting \"memory_limit\" admits.",
    "about 781 KiB: 781 KiB for the index of the groups and 80 B for the grouping of the rows; the 4 rows of `x` by `id`",
    "r8setting(key = \"memory_limit\") lists its sources"
  )) {
    expect_match(msg, part, fixed = TRUE)
  }
  # One key: no suggestion of fewer keys.
  expect_no_match(msg, "fewer key columns", fixed = TRUE)
  # The arrays of the rows, admitted before the grouping, are the first need.
  expect_identical(need_of(call), 80)
  with_opts(list(r8.memory_limit = 800088), {
    expect_identical(call()$m, c(2.5, 3, 2))
  })
  with_opts(list(r8.memory_limit = 800087), {
    refuses(call(), "summarize_memory")
  })
})

test_that("a map by two keys admits the direct index of the groups of the first key times the places of the second, and is refused above the limit", {
  x <- Raven(
    a = c(1L, 2L, 1L, 2L),
    b = c(0L, 50000L, 50000L, 0L),
    v = c(1, 2, 3, 4)
  )
  call <- function() {
    r8map(x, calc(mean(each("v"))), by = c("a", "b"), verbosity = 0L)
  }
  with_opts(list(r8.memory_limit = 100000), {
    e <- refuses(call(), "map_memory")
    refuses(
      r8explain(r8map(x, calc(mean(each("v"))), by = c("a", "b"))),
      "map_memory"
    )
  })
  msg <- conditionMessage(e)
  for (part in c(
    "The map needs about 391 KiB of memory, more than the 97.7 KiB that the setting \"memory_limit\" admits.",
    "about 391 KiB: 391 KiB for the index of the groups and 144 B for the grouping of the rows; the 4 rows of `x` by `a`, `b`",
    "group by fewer key columns with `by`"
  )) {
    expect_match(msg, part, fixed = TRUE)
  }
  # The first key's 2 values, `NaN`, and a missing key: 4 places for the one
  # group so far; then the 2 groups times the 50,003 places of `b`, beside
  # the 144 bytes of the arrays.
  need <- 144 + 2 * 50003 * 4
  with_opts(list(r8.memory_limit = need), {
    expect_identical(call()$v, c(1, 3, 4, 2))
  })
  with_opts(list(r8.memory_limit = need - 1), refuses(call(), "map_memory"))
})

test_that("a summary by a key of texts admits the hash of its distinct texts before each growth, and r8set() with keys refuses as its own call", {
  x <- Raven(key = sprintf("k%04d", c(1:1000, 1:1000)), v = as.double(1:2000))
  call <- function() {
    r8summarize(x, calcs(n = n()), by = "key", verbosity = 0L)
  }
  with_opts(list(r8.memory_limit = 100000), {
    e <- refuses(call(), "summarize_memory")
    s <- refuses(
      r8set(x, list(n = calc(n())), by = "key", verbosity = 0L),
      "set_memory"
    )
  })
  # The table of the host's keys doubles from 512 slots to 1,024 beside the
  # table before it: 51.0 KiB with the places of their texts.
  expect_match(
    conditionMessage(e),
    "about 114 KiB: 62.5 KiB for the grouping of the rows and 51.0 KiB for the index of the groups; the 2,000 rows of `x` by `key`",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(s),
    "^The computation needs about [0-9.]+ KiB of memory"
  )
  # The grouping's arrays, then each growth of the hash, a larger need.
  needs <- numeric()
  limit <- 1
  repeat {
    r <- with_opts(
      list(r8.memory_limit = limit),
      tryCatch(call(), error = identity)
    )
    if (!inherits(r, "error")) {
      break
    }
    needs <- c(needs, stated_need(r))
    limit <- ceiling(needs[[length(needs)]] * 1.01)
  }
  expect_gt(length(needs), 3L)
  expect_identical(needs[[1L]], 2000 * 32)
  expect_identical(r$n, rep(2L, 1000L))
})

test_that("a grouping that needs more than half the limit runs with the message memory_share of its function", {
  x <- wide_ids()
  with_opts(list(r8.memory_limit = 1000000), {
    command_end()
    m <- expect_message(
      r8summarize(x, calcs(m = mean(v)), by = "id"),
      class = "r8_cost"
    )
    expect_s3_class(m, "r8_info_memory_share")
    expect_identical(m[["function_name"]], "R8::summarize")
    expect_match(
      conditionMessage(m),
      "^`r8summarize\\(\\)` allocates about 781 KiB, 80% of the 977 KiB that the setting \"memory_limit\" states\\. \\[memory_share\\]\n  781 KiB for the index of the groups"
    )
    expect_null(command_end())
    expect_silent(r8summarize(x, calcs(m = mean(v)), by = "id", verbosity = 0L))
    expect_null(command_end())
  })
  # Under the built-in limit, a need below 64 MiB reads nothing and runs.
  with_opts(list(r8.memory_limit = NULL), {
    with_env(c(R8_MEMORY_LIMIT = ""), {
      expect_silent(r8summarize(x, calcs(m = mean(v)), by = "id"))
    })
  })
})

test_that("a pivot by one key of integers admits the direct index of the ids beside its grouping", {
  x <- Raven(
    id = c(1L, 100000L, 5L, 1L),
    test = c("a", "a", "a", "b"),
    value = c(1, 2, 3, 4)
  )
  with_opts(list(r8.memory_limit = 100000), {
    e <- refuses(
      r8pivot(x, "test", values_from = "value", by = "id", verbosity = 0L),
      "pivot_memory"
    )
  })
  msg <- conditionMessage(e)
  expect_match(
    msg,
    "781 KiB for the index of the groups and [0-9]+ B for the grouping of the rows; the 4 rows of `x`"
  )
})
