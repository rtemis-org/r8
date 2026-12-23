# helper-memory.R
# ::R8::
# 2026- EDG rtemis.org

# The memory of a call: the bytes that a pivot, a join, an unpivot, or a
# grouping of rows by keys needs, which its refusal states.
# spec: R8/class-system#the-memory-of-a-call

# The bytes that the refusal `e` states, to 3 significant digits.
stated_need <- function(e) {
  hit <- regmatches(
    conditionMessage(e),
    regexec("needs about ([0-9.]+) (B|KiB|MiB|GiB)", conditionMessage(e))
  )[[1L]]
  unit <- c(B = 1, KiB = 1024, MiB = 1024^2, GiB = 1024^3)
  as.numeric(hit[[2L]]) * unit[[hit[[3L]]]]
}

# The bytes that `call()`, a function of no arguments that makes a pivot, a
# join, an unpivot, or a grouping of rows by keys, needs, as its refusal under
# a setting `memory_limit` of 1 byte states them, to 3 significant digits.
need_of <- function(call) {
  e <- with_opts(
    list(r8.memory_limit = 1),
    tryCatch(call(), error = identity)
  )
  stated_need(e)
}

# The bytes that `call()` needs at its largest step: the setting
# `memory_limit` rises from 1 byte to the need that each refusal states until
# the call runs, by 1% more where the need is stated to 3 significant digits.
largest_need <- function(call) {
  limit <- 1
  repeat {
    e <- with_opts(
      list(r8.memory_limit = limit),
      tryCatch(
        {
          call()
          NULL
        },
        error = identity
      )
    )
    if (is.null(e)) {
      return(limit)
    }
    need <- stated_need(e)
    limit <- if (need < 1024) need else ceiling(need * 1.01)
  }
}
