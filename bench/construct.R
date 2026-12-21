# construct.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The time of a constructor's call of a struct of `k` double fields, which the
# constructor reads from its frame, at 10, 50, 200, 1,000, and 5,000 fields.
# Each case is the median of `bench::mark()` over at least 5 calls, with the
# bytes it allocates, for the arguments given by `do.call()` (constants), as
# literals in a byte-compiled caller, as symbols, and as calls; with half the
# fields left to their defaults; and with one required field not supplied and
# one passed through as missing, which construction refuses. Where the build
# has the test hook of the frame's pass (`.r8_native[["frame_pass"]]`), each
# case also runs with the pass on from 0 fields (`pass`) and off (`each`),
# which sets the number of fields from which the pass runs. Run from the
# repository root against an installed release build of R8: `R_LIBS=<library>
# Rscript bench/construct.R [fields=<k1>,<k2>,...] [forms=<pattern>]`.
# spec: R8/class-system#validation-messages

argument <- function(key, default) {
  given <- grep(paste0("^", key, "="), commandArgs(trailingOnly = TRUE), value = TRUE)
  if (length(given)) sub(paste0("^", key, "="), "", given[[1L]]) else default
}
counts <- as.integer(strsplit(argument("fields", "10,50,200,1000,5000"), ",", fixed = TRUE)[[1L]])
forms <- argument("forms", ".")
suppressMessages(library(R8))
hook <- R8:::.r8_native[["frame_pass"]]
paths <- if (is.null(hook)) list(auto = NULL) else list(auto = NULL, each = 1e9, pass = 0)
threshold <- if (is.null(hook)) NULL else .Call(hook, NA_real_, FALSE)

# A function of no arguments whose body is `body`, byte-compiled, in `env`.
compiled <- function(body, env = globalenv()) {
  compiler::cmpfun(as.function(list(body), envir = env))
}

cases <- function(k) {
  names <- paste0("x", seq_len(k))
  values <- stats::setNames(as.list(as.numeric(seq_len(k))), names)
  fields <- stats::setNames(lapply(names, function(n) type_double()), names)
  Type <- new_struct(paste0("Construct", k), fields = fields)
  half <- seq_len(k %/% 2L)
  defaults <- fields
  defaults[-half] <- lapply(defaults[-half], function(t) field(t, default = 0))
  Half <- new_struct(paste0("ConstructHalf", k), fields = defaults)
  at <- new.env(hash = TRUE)
  list2env(stats::setNames(values, paste0("s", seq_len(k))), at)
  at$id <- function(v) v
  at$Type <- Type
  call_of <- function(args) as.call(c(list(quote(Type)), args))
  symbols <- lapply(paste0("s", seq_len(k)), as.name)
  calls <- lapply(values, function(v) call("id", v))
  passed <- c(list(x1 = quote(y)), values[-1L])
  through <- compiler::cmpfun(as.function(c(alist(y = ), call_of(passed)), envir = at))
  list(
    constants = function() do.call(Type, values),
    literals = compiled(call_of(values), at),
    symbols = compiled(call_of(stats::setNames(symbols, names)), at),
    calls = compiled(call_of(stats::setNames(calls, names)), at),
    defaults = function() do.call(Half, values[half]),
    not_supplied = function() tryCatch(do.call(Type, values[-1L]), r8_error = identity),
    passed_missing = function() tryCatch(through(), r8_error = identity)
  )
}

cat(sprintf("%s, R %s, %s\n", format(Sys.time(), "%F %T %Z"), getRversion(), Sys.info()[["machine"]]))
cat("fields form path median_us mem_alloc_bytes\n")
for (k in counts) {
  fs <- cases(k)
  for (form in grep(forms, names(fs), value = TRUE)) {
    for (path in names(paths)) {
      if (!is.null(paths[[path]])) .Call(hook, paths[[path]], FALSE)
      m <- bench::mark(fs[[form]](), min_iterations = 5L, max_iterations = 2000L, min_time = 0.2, check = FALSE)
      if (!is.null(hook)) .Call(hook, threshold, FALSE)
      cat(sprintf("%d %s %s %.2f %.0f\n", k, form, path, as.numeric(m$median) * 1e6, as.numeric(m$mem_alloc)))
    }
  }
}
