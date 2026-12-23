# conform.R
# ::r8 bench::
# 2026- EDG rtemis.org

# r8conform() of a list of fields: a struct of 10, 1,000, and 5,000 fields,
# one in ten of them a factor given as texts ("fields"), and a struct with a
# list of 100 and 10,000 structs of 5 fields, given as lists ("structs"). Each
# call builds the value: it conforms each field, constructs each nested struct
# and then the outer one, and checks every value. Times are the median of
# `reps` calls, in ms, after one call that is not counted.
# Two builds are compared by alternating runs against their libraries:
# `R_LIBS=<library of R8> Rscript bench/conform.R`.
# spec: R8/class-system#traits-equality-and-conformance-in-r

suppressPackageStartupMessages(library(R8))

ms <- function(f, reps) {
  f()
  stats::median(replicate(reps, system.time(f())[["elapsed"]])) * 1000
}

# A call shorter than the clock's step runs `times` times.
timed <- function(f, times, reps = 7L) {
  ms(
    function() {
      for (i in seq_len(times)) {
        f()
      }
    },
    reps
  ) /
    times
}

levels <- c("low", "mid", "high")

fields <- function(n) {
  is_text <- seq_len(n) %% 10L == 0L
  types <- ifelse(
    is_text,
    list(type_factor(levels)),
    list(type_vec(type_double()))
  )
  given <- ifelse(is_text, list(c("mid", "low")), list(c(1, 2)))
  names(types) <- names(given) <- paste0("f", seq_len(n))
  Wide <- new_struct(paste0("Wide", n), fields = types)
  function() r8conform(given, Wide)
}

structs <- function(n) {
  Item <- new_struct(
    "Item",
    fields = list(
      a = type_double(),
      b = type_integer(),
      c = type_character(),
      g = type_factor(levels),
      v = type_vec(type_double())
    )
  )
  Items <- new_struct("Items", fields = list(items = type_vec(Item)))
  item <- list(a = 1, b = 2L, c = "x", g = "mid", v = c(1, 2))
  given <- list(items = rep(list(item), n))
  function() r8conform(given, Items)
}

main <- function() {
  options(r8.namespace = "bench")
  cat("R8", as.character(packageVersion("R8")), "\n\n")
  out <- rbind(
    data.frame(case = "fields", n = 10L, ms = timed(fields(10L), 200L)),
    data.frame(case = "fields", n = 1000L, ms = timed(fields(1000L), 5L)),
    data.frame(case = "fields", n = 5000L, ms = timed(fields(5000L), 1L, 5L)),
    data.frame(case = "structs", n = 100L, ms = timed(structs(100L), 5L)),
    data.frame(
      case = "structs",
      n = 10000L,
      ms = timed(structs(10000L), 1L, 3L)
    )
  )
  out$ms <- signif(out$ms, 4L)
  print(out, row.names = FALSE)
}

if (sys.nframe() == 0L) {
  main()
}
