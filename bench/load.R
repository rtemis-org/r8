# load.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The time of `loadNamespace("R8")`, each load in a fresh process. With one
# library, `loads` loads whole and `loads` in pieces: the read of the code
# (`sys.source`, whose file calls `lazyLoad()`), the registration of the S3 methods, the shared object
# (`library.dynam`), each statement of `.onLoad()`, and the rest. The pieces are
# timed by a copy of `loadNamespace()` whose calls of those functions are
# wrapped in a clock. With two libraries, `loads` pairs of whole loads that
# alternate, the first library first in odd pairs, and the paired difference
# with its 95% interval; the same library given twice shows the noise. R's
# collections are held off, as in the time pass of tables/worker.R, since a load
# that reaches one takes several milliseconds more.
# Usage, against installed release builds of R8:
# Rscript bench/load.R <library> [<other library>] [loads=100].
# spec: R8/class-system#registry

args <- commandArgs(trailingOnly = TRUE)

# %% The load of one process ----
if (length(args) == 3L && args[[1L]] == "child") {
  lib <- args[[3L]]
  if (args[[2L]] == "whole") {
    # The clock is read without a function of this script: R compiles a function
    # at its second call, and loads the package compiler for it, about 4 ms.
    t0 <- Sys.time()
    loadNamespace("R8", lib.loc = lib)
    t1 <- Sys.time()
    cat(sprintf("whole\t%.4f\n", as.numeric(t1 - t0, units = "secs") * 1e3))
    quit(save = "no")
  }
  pieces <- new.env()
  clock <- compiler::cmpfun(function() as.numeric(Sys.time()) * 1e3)
  timed <- compiler::cmpfun(function(name, value) {
    t0 <- clock()
    force(value)
    pieces[[name]] <- (if (is.null(pieces[[name]])) 0 else pieces[[name]]) + clock() - t0
    invisible(value)
  })
  # `.onLoad()` of the namespace `env` with a clock around each statement; the
  # assignments of the C routines are one piece.
  time_hook <- function(env) {
    hook <- env[[".onLoad"]]
    b <- body(hook)
    for (i in seq_along(b)[-1L]) {
      text <- deparse(b[[i]], nlines = 1L)[[1L]]
      name <- if (startsWith(text, "assign(\".r8_c_")) "assign(\".r8_c_*\")" else substr(text, 1L, 50L)
      b[[i]] <- as.call(list(timed, paste(".onLoad:", name), b[[i]]))
    }
    body(hook) <- b
    assign(".onLoad", hook, envir = env)
  }
  steps <- c(
    "readRDS", "makeNamespace", "namespaceImport", "namespaceImportFrom", "sys.source", "registerS3methods",
    "library.dynam", "assignNativeRoutines", "namespaceExport", "sealNamespace"
  )
  wrap <- function(e) {
    if (is.symbol(e[[1L]])) {
      f <- as.character(e[[1L]])
      if (f %in% steps) {
        return(as.call(list(timed, f, e)))
      }
      if (f == "runHook") {
        return(call("{", as.call(list(time_hook, quote(env))), e))
      }
    }
    for (i in seq_along(e)) {
      if (is.call(e[[i]])) e[[i]] <- wrap(e[[i]])
    }
    e
  }
  load <- loadNamespace
  body(load) <- wrap(body(load))
  load <- compiler::cmpfun(load)
  t0 <- clock()
  load("R8", lib.loc = lib)
  whole <- clock() - t0
  parts <- unlist(as.list(pieces, all.names = TRUE))
  cat(sprintf("%s\t%.4f\n", c(names(parts), "the rest", "all pieces"), c(parts, whole - sum(parts), whole)), sep = "")
  quit(save = "no")
}

# %% The driver ----
libs <- normalizePath(grep("^loads=", args, value = TRUE, invert = TRUE), mustWork = TRUE)
if (!length(libs) %in% 1:2) {
  stop("Usage: Rscript bench/load.R <library> [<other library>] [loads=100]")
}
loads <- as.integer(sub("^loads=", "", c(grep("^loads=", args, value = TRUE), "loads=100")[[1L]]))
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[[1L]])
load_once <- function(lib, mode) {
  lines <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script), "child", mode, shQuote(lib)),
    stdout = TRUE,
    env = c("R_VSIZE=8G", "R_NSIZE=50000000")
  )
  if (!is.null(attr(lines, "status"))) stop("A load of R8 from ", lib, " failed")
  cells <- strsplit(lines, "\t", fixed = TRUE)
  stats::setNames(as.numeric(vapply(cells, `[[`, "", 2L)), vapply(cells, `[[`, "", 1L))
}
# The first load of each library reads its files from the disk.
for (lib in libs) load_once(lib, "whole")

if (length(libs) == 1L) {
  # A whole load and one in pieces alternate, so that a change in the machine's
  # state reaches both.
  whole <- numeric(loads)
  pieces <- vector("list", loads)
  for (i in seq_len(loads)) {
    whole[[i]] <- load_once(libs, "whole")
    pieces[[i]] <- load_once(libs, "pieces")
  }
  cat(sprintf("whole: median %.2f ms, quartiles %.2f to %.2f, %d loads\n\n", stats::median(whole), stats::quantile(whole, 0.25), stats::quantile(whole, 0.75), loads))
  names <- unique(unlist(lapply(pieces, names)))
  ms <- vapply(names, function(n) stats::median(vapply(pieces, `[[`, 0, n)), 0)
  ms <- ms[order(names == "all pieces", -ms)]
  print(
    data.frame(ms = round(ms, 3), share = round(100 * ms / ms[["all pieces"]], 1), piece = names(ms)),
    row.names = FALSE, right = FALSE
  )
} else {
  ms <- vapply(seq_len(loads), function(i) {
    t <- numeric(2L)
    for (j in if (i %% 2L == 1L) 1:2 else 2:1) t[[j]] <- load_once(libs[[j]], "whole")
    t
  }, numeric(2L))
  d <- ms[2L, ] - ms[1L, ]
  ci <- stats::t.test(d)$conf.int
  cat(sprintf("%s: median %.2f ms\n", libs, apply(ms, 1L, stats::median)), sep = "")
  cat(sprintf("second less first: %.3f ms, 95%% interval %.3f to %.3f, %d pairs\n", mean(d), ci[[1L]], ci[[2L]], loads))
}
