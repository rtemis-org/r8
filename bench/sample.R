# sample.R
# ::r8 bench::
# 2026- EDG rtemis.org

# A profile of this process by macOS's `sample`, which records the C, C++, and
# Rust frames of a run every millisecond: `sample_run()` gives the call graph,
# `inclusive_samples()` the samples of each function with the functions that it
# calls, and `self_samples()` those of its own code. parts.R and crossings.R
# source this file from the repository root.
# spec: R8/class-system#checks-at-a-call

# The call graph of `run()`, called again and again for `seconds` seconds: the
# `depth`, the `count` of samples, and the `name` of each node, in the order of
# the graph, the `total` of the samples, and the `file` of sample's output,
# named by `what`.
sample_run <- function(run, seconds, what) {
  # Outside R's session directory, which R removes at exit.
  out <- tempfile(paste0("sample-", what, "-"), tmpdir = dirname(tempdir()), fileext = ".txt")
  system2(
    "/usr/bin/sample",
    c(Sys.getpid(), max(1L, as.integer(seconds) - 1L), "-mayDie", "-file", out),
    stdout = FALSE,
    stderr = FALSE,
    wait = FALSE
  )
  t0 <- Sys.time()
  while (as.numeric(Sys.time() - t0, units = "secs") < seconds) {
    run()
  }
  # `sample` writes the file once it has symbolicated the stacks.
  t0 <- Sys.time()
  while (!file.exists(out) && as.numeric(Sys.time() - t0, units = "secs") < 60) {
    Sys.sleep(0.5)
  }
  Sys.sleep(1)
  lines <- readLines(out)
  # One line per node, "<tree> <count> <symbol>  (in <image>) ...", the node's
  # depth given by the column of its count.
  graph <- lines[seq(grep("^Call graph:", lines) + 1L, grep("^Total number in stack", lines) - 1L)]
  graph <- graph[grepl("^[ +!:|]+[0-9]+ ", graph)]
  depth <- as.integer(regexpr("[0-9]", graph))
  count <- as.integer(sub("^[ +!:|]+([0-9]+) .*$", "\\1", graph))
  name <- sub("^[ +!:|]+[0-9]+ (.*?)\\s+\\(in .*$", "\\1", graph, perl = TRUE)
  list(depth = depth, count = count, name = name, total = count[[which.min(depth)]], file = out)
}

# The samples of each function of `graph`, those of its nodes that have no
# ancestor of the same name.
inclusive_samples <- function(graph) {
  own <- integer(length(graph$count))
  stack <- integer()
  for (k in seq_along(graph$count)) {
    stack <- stack[graph$depth[stack] < graph$depth[[k]]]
    if (!(graph$name[[k]] %in% graph$name[stack])) own[[k]] <- graph$count[[k]]
    stack <- c(stack, k)
  }
  sort(vapply(split(own, graph$name), sum, 0L), decreasing = TRUE)
}

# The samples of each function of `graph` in its own code: those of its nodes
# less those of their children.
self_samples <- function(graph) {
  own <- graph$count
  stack <- integer()
  for (k in seq_along(graph$count)) {
    stack <- stack[graph$depth[stack] < graph$depth[[k]]]
    n <- length(stack)
    if (n > 0L) own[[stack[[n]]]] <- own[[stack[[n]]]] - graph$count[[k]]
    stack <- c(stack, k)
  }
  sort(vapply(split(own, graph$name), sum, 0L), decreasing = TRUE)
}
