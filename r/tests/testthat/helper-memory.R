# helper-memory.R
# ::R8::
# 2026- EDG rtemis.org

# The memory of a call: the bytes that a pivot, a join, or an unpivot needs,
# which its refusal states.
# spec: R8/class-system#the-memory-of-a-call

# The bytes that `call()`, a function of no arguments that makes a pivot, a
# join, or an unpivot, needs, as its refusal under a setting `memory_limit` of
# 1 byte states them, to 3 significant digits.
need_of <- function(call) {
  e <- with_opts(
    list(r8.memory_limit = 1),
    tryCatch(call(), error = identity)
  )
  hit <- regmatches(
    conditionMessage(e),
    regexec("needs about ([0-9.]+) (B|KiB|MiB|GiB)", conditionMessage(e))
  )[[1L]]
  unit <- c(B = 1, KiB = 1024, MiB = 1024^2, GiB = 1024^3)
  as.numeric(hit[[2L]]) * unit[[hit[[3L]]]]
}
