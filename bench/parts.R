# parts.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The parts of the cost of a typed call. Each row adds one part of the code that
# R8 writes into a typed function's closure to a function that takes the same
# three arguments, `f(a, 1L, 1)`: the call of a C routine that does nothing
# (bench/parts.c, compiled with R CMD SHLIB), each argument that R8's routine
# `check` took at r8 e84c1a5 (`environment()`, the key, and the dispatch
# cache), the forcing of the arguments' promises, and R8's routines themselves;
# then other forms of the same arguments: the values, through `.Call()` and
# `.External()`, and the frame as a closure made in it, `function() NULL`. For a
# return type: `withVisible()`, the branch on the visibility, the routine
# `result`, and a routine that takes the value alone. A typed generic against
# an untyped one. A row reports the time of a call and the time beyond its
# group's base, the minimum of `rounds` rounds of a byte-compiled loop, all in
# one process.
# With `profile`, the script instead calls the typed function in a loop for
# `seconds` seconds while macOS's `sample` records the process, and prints the
# samples of R's and R8's routines of a call, each counted where no caller of
# the same name holds it, as a share of all samples.
# Usage:
# Rscript bench/parts.R lib [rounds]
# Rscript bench/parts.R lib profile [seconds] [function]
# with the release build of R8 installed in the library `lib`; `function` is
# `check` (the default), `result`, or `generic`.
# spec: R8/class-system#checks-at-a-call

arg <- commandArgs(trailingOnly = TRUE)
if (length(arg) == 0L) {
  stop("Usage: Rscript bench/parts.R lib [rounds | profile [seconds] [function]]")
}
.libPaths(c(arg[[1L]], .libPaths()))
profile <- length(arg) > 1L && identical(arg[[2L]], "profile")
rounds <- if (!profile && length(arg) > 1L) as.integer(arg[[2L]]) else 11L
suppressPackageStartupMessages(library(R8))
options(r8.namespace = "benchparts")
cf <- compiler::cmpfun
ns <- asNamespace("R8")

# The routines of parts.c, held in a hashed environment, as R8's namespace holds
# R8's.
dir <- tempfile("parts")
dir.create(dir)
invisible(file.copy(file.path("bench", "parts.c"), dir))
owd <- setwd(dir)
status <- system2(
  file.path(R.home("bin"), "R"),
  c("CMD", "SHLIB", "parts.c"),
  stdout = FALSE,
  stderr = FALSE
)
setwd(owd)
if (status != 0L) {
  stop("R CMD SHLIB parts.c failed")
}
dll <- dyn.load(file.path(dir, paste0("parts", .Platform$dynlib.ext)))
benv <- new.env(hash = TRUE)
for (name in c(
  "noop0", "noop1", "noop2", "noop3", "noop4", "true5", "force3",
  "closure3", "external", "value2"
)) {
  assign(name, getNativeSymbolInfo(paste0("parts_", name), dll)$address, envir = benv)
}

one <- function(x, n, tol) 1
A <- new_struct("A", fields = list(a = type_double()))
t_scalar <- cf(new_function(
  "t_scalar",
  function(x, n = arg(type_integer(min = 0L)), tol = arg(type_double(min = 0))) 1
))
t_out <- cf(new_function("t_out", function(x, n, tol) one(x, n, tol), return_type = type_double()))
g_none <- generic("g_none", params(x, n, tol))
implement(g_none, A) <- one
g_none <- cf(g_none)
g_scalar <- generic(
  "g_scalar",
  params(x, n = R8::arg(R8::type_integer(min = 0L)), tol = R8::arg(R8::type_double(min = 0)))
)
implement(g_scalar, A) <- one
g_scalar <- cf(g_scalar)

key <- quote(`benchparts::t_scalar`)
made <- function(body) {
  cf(as.function(c(alist(x = , n = , tol = ), body), envir = globalenv()))
}
f_none <- made(quote(1))
f_out <- made(quote(one(x, n, tol)))
noop0 <- get("noop0", envir = benv)
row <- function(group, part, f, base) {
  list(group = group, part = part, f = f, base = base)
}
rows <- list(
  row("check", "a closure", f_none, f_none),
  row("check", ".Call() of a constant routine", made(bquote({
    .Call(.(noop0))
    1
  })), f_none),
  row("check", ".Call() of a routine through `$`", made(bquote({
    .Call(.(benv)$noop0)
    1
  })), f_none),
  row("check", "+ environment()", made(bquote({
    .Call(.(benv)$noop1, environment())
    1
  })), f_none),
  row("check", "+ quote(key)", made(bquote({
    .Call(.(benv)$noop2, environment(), quote(.(key)))
    1
  })), f_none),
  row("check", "+ the dispatch cache through `$`: the arguments of `check`", made(bquote({
    .Call(.(benv)$noop3, environment(), quote(.(key)), .(ns)$.r8_dispatch)
    1
  })), f_none),
  row("check", "+ forcing `n` and `tol` in C", made(bquote({
    .Call(.(benv)$force3, environment(), quote(.(key)), .(ns)$.r8_dispatch)
    1
  })), f_none),
  row("check", "R8's routine `check`, two scalars", t_scalar, f_none),
  row("check", "the values as arguments: quote(key), n, tol", made(bquote({
    .Call(.(benv)$noop3, quote(.(key)), n, tol)
    1
  })), f_none),
  row("check", "the same through .External()", made(bquote({
    .External(.(benv)$external, quote(.(key)), n, tol)
    1
  })), f_none),
  row("check", "a closure made in the frame for environment(), its frame read", made(bquote({
    .Call(.(benv)$closure3, function() NULL, quote(.(key)), .(ns)$.r8_dispatch)
    1
  })), f_none),
  row("check", "the same without the dispatch cache", made(bquote({
    .Call(.(benv)$noop2, function() NULL, quote(.(key)))
    1
  })), f_none),
  row("result", "a closure that calls one()", f_out, f_out),
  row("result", "withVisible() and the branch", made(quote({
    .r8_v <- withVisible(one(x, n, tol))
    if (TRUE) .r8_v[[1L]] else invisible(.r8_v[[1L]])
  })), f_out),
  row("result", "+ the arguments of `result`", made(bquote({
    .r8_v <- withVisible(one(x, n, tol))
    if (.Call(.(benv)$true5, .r8_v, NULL, quote(.(key)), NULL, .(ns)$.r8_dispatch)) {
      .r8_v[[1L]]
    } else {
      invisible(.r8_v[[1L]])
    }
  })), f_out),
  row("result", "R8's routine `result`, a double", t_out, f_out),
  row("result", "the value through a routine, without withVisible()", made(bquote({
    .Call(.(benv)$value2, quote(.(key)), one(x, n, tol))
  })), f_out),
  row("generic", "an untyped generic", g_none, g_none),
  row("generic", "a typed generic, two scalars", g_scalar, g_none)
)

loop <- cf(function(f, x, n, tol, k) {
  for (i in seq_len(k)) {
    f(x, n, tol)
  }
})
time <- function(expr, k) {
  t0 <- Sys.time()
  expr
  as.numeric(Sys.time() - t0, units = "secs") / k * 1e9
}
a <- A(a = 1)

if (profile) {
  seconds <- if (length(arg) > 2L) as.numeric(arg[[3L]]) else 5
  what <- if (length(arg) > 3L) arg[[4L]] else "check"
  f <- switch(what, check = t_scalar, result = t_out, generic = g_scalar)
  # Outside R's session directory, which R removes at exit.
  out <- tempfile(paste0("sample-", what, "-"), tmpdir = dirname(tempdir()), fileext = ".txt")
  loop(f, a, 1L, 1, 1e5)
  system2(
    "/usr/bin/sample",
    c(Sys.getpid(), max(1L, as.integer(seconds) - 1L), "-mayDie", "-file", out),
    stdout = FALSE,
    stderr = FALSE,
    wait = FALSE
  )
  t0 <- Sys.time()
  while (as.numeric(Sys.time() - t0, units = "secs") < seconds) {
    loop(f, a, 1L, 1, 1e5)
  }
  # `sample` writes the file once it has symbolicated the stacks.
  t0 <- Sys.time()
  while (!file.exists(out) && as.numeric(Sys.time() - t0, units = "secs") < 60) {
    Sys.sleep(0.5)
  }
  Sys.sleep(1)
  lines <- readLines(out)
  # The call graph: one line per node, "<tree> <count> <symbol>  (in <image>)
  # ...", the node's depth given by the column of its count. A function's
  # samples are those of its nodes that have no ancestor of the same name.
  graph <- lines[seq(grep("^Call graph:", lines) + 1L, grep("^Total number in stack", lines) - 1L)]
  graph <- graph[grepl("^[ +!:|]+[0-9]+ ", graph)]
  depth <- regexpr("[0-9]", graph)
  count <- as.integer(sub("^[ +!:|]+([0-9]+) .*$", "\\1", graph))
  name <- sub("^[ +!:|]+[0-9]+ ([^ ]+) .*$", "\\1", graph)
  total <- count[[which.min(depth)]]
  inclusive <- function(fn) {
    stack <- character()
    at <- integer()
    n <- 0L
    for (k in seq_along(graph)) {
      keep <- at < depth[[k]]
      stack <- stack[keep]
      at <- at[keep]
      if (name[[k]] == fn && !(fn %in% stack)) {
        n <- n + count[[k]]
      }
      stack <- c(stack, name[[k]])
      at <- c(at, depth[[k]])
    }
    n
  }
  parts <- c(
    "do_dotcall",
    "do_envir",
    "do_withVisible",
    "R_subset3_dflt",
    "R_getVarEx",
    "forcePromise",
    "checked_call",
    "r8_signature_forced",
    "r8_signature_test",
    "r8_result",
    "r8_signature_result",
    "Rf_mkCharLenCE",
    "R_gc_internal"
  )
  n <- vapply(parts, inclusive, 0L)
  print(
    data.frame(`function` = parts, samples = n, share = round(100 * n / total, 1), check.names = FALSE),
    row.names = FALSE
  )
  cat(sprintf("%d samples; the output of sample: %s\n", total, out))
  quit(save = "no")
}

measure <- function(r) {
  c(time(loop(r[["f"]], a, 1L, 1, 1e5), 1e5), time(loop(r[["base"]], a, 1L, 1, 1e5), 1e5))
}
for (r in rows) {
  measure(r)
}
out <- lapply(rows, function(r) {
  m <- replicate(rounds, measure(r))
  data.frame(
    group = r[["group"]],
    part = r[["part"]],
    call_ns = round(min(m[1L, ])),
    beyond_ns = round(min(m[1L, ]) - min(m[2L, ]))
  )
})
print(do.call(rbind, out), row.names = FALSE)
