# worker.R
# ::r8 bench::
# 2026- EDG rtemis.org

# The worker of R for `bench/hosts.sh`: `R --no-echo --file=worker.R --args
# <library of worker.c> R8|bare`. It answers an empty call, and takes a table
# through a file, which `r8read()` and `r8write()` read and write. `bare` leaves
# R8 out, for the start of R alone.

args <- commandArgs(TRUE)
dyn.load(args[1L])
if (args[2L] == "R8") {
  suppressPackageStartupMessages(library(R8))
}

send <- function(op, body = raw()) {
  # The length as a 64-bit integer of a little-endian machine, below 2^31.
  size <- c(writeBin(length(body), raw(), size = 4L), raw(4L))
  # Invisible: a value that R prints goes to the caller, between two messages.
  invisible(.Call("give_bytes", c(charToRaw(op), size, body)))
}

ms <- function(expr) {
  from <- Sys.time()
  force(expr)
  as.numeric(Sys.time() - from, units = "secs") * 1000
}

send("h")
k <- 0L
while (!is.null(head <- .Call("take_bytes", 9))) {
  op <- rawToChar(head[1L])
  size <- readBin(head[2:5], "integer", size = 4L)
  body <- .Call("take_bytes", size)
  if (op == "e") {
    send("e")
    next
  }
  stopifnot(op %in% c("f", "F"))
  parts <- strsplit(rawToChar(body), " ", fixed = TRUE)[[1L]]
  read <- ms(x <- r8read(parts[1L], verbosity = 0))
  unlink(parts[1L])
  wrote <- 0
  if (op == "F") {
    k <- k + 1L
    file <- file.path(tempdir(), paste0(k, ".r8d"))
    wrote <- ms(r8write(x, file, verbosity = 0))
    send("f", charToRaw(paste(file, parts[2L])))
  }
  send("a", writeBin(c(read, wrote, .Call("peak_mb")), raw()))
}
