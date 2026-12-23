# trim-vendor.R
# ::R8::
# 2026- EDG rtemis.org

# Rewrites src/rust/vendor.tar.xz without the files that no build of a crate
# reads: the directories of tests, benchmarks, examples, and fuzzing at the root
# of each vendored crate. Every license file stays, and so does each file that
# the crate's sources include or its manifest names as a library or a build
# script. The entries of the removed files leave the crate's
# .cargo-checksum.json, whose files cargo compares before a build.
# `just vendor` runs it after vendoring; it runs from the package root.
# spec: R8/class-system#repository-and-build

archive <- file.path(getwd(), "src/rust/vendor.tar.xz")
unread <- c("tests", "benches", "examples", "testdata", "bench", "fuzz")
license <- "licen[sc]e|copying|copyright|notice"

# `status` -> nothing: an error where the shell command failed.
run <- function(command) {
  if (system(command) != 0L) stop("Failed: ", command)
}

# (crate, files) -> the files, relative to the crate's root, that the crate's
# sources outside `unread` include, or that its manifest names outside its
# targets of tests, benchmarks, and examples.
read_by_build <- function(crate, files) {
  top <- sub("/.*", "", files)
  sources <- files[grepl("[.]rs$", files) & !(top %in% unread)]
  found <- lapply(sources, function(f) {
    x <- readLines(file.path(crate, f), warn = FALSE, encoding = "bytes")
    x <- grep("include|path *=", x, value = TRUE, useBytes = TRUE)
    names <- unlist(regmatches(x, gregexpr('"[^"]+"', x, useBytes = TRUE)))
    names <- sub("^/", "", gsub('"', "", names, useBytes = TRUE))
    c(names, file.path(dirname(f), names, recursive = TRUE))
  })
  manifest <- readLines(file.path(crate, "Cargo.toml"), warn = FALSE)
  section <- cumsum(grepl("^\\[", manifest))
  heads <- c("", grep("^\\[", manifest, value = TRUE))[section + 1L]
  own <- manifest[heads %in% c("[package]", "[lib]")]
  own <- own[grepl("^(path|build) *=", own)]
  c(unlist(found), gsub('.*= *"|".*', "", own))
}

# path -> the path without `.` and `..`.
resolved <- function(path) {
  vapply(
    strsplit(path, "/", fixed = TRUE),
    function(p) {
      out <- character()
      for (s in p[!(p %in% c("", "."))]) {
        out <- if (s == "..") out[-length(out)] else c(out, s)
      }
      paste(out, collapse = "/")
    },
    ""
  )
}

# crate -> the number of files removed.
trim <- function(crate) {
  files <- list.files(crate, all.files = TRUE, recursive = TRUE)
  top <- sub("/.*", "", files)
  inside <- grepl("/", files, fixed = TRUE) & top %in% unread
  if (!any(inside)) {
    return(0L)
  }
  read <- inside & files %in% resolved(read_by_build(crate, files))
  if (any(read)) {
    message(basename(crate), " keeps ", paste(files[read], collapse = ", "))
  }
  gone <- files[inside & !read & !grepl(license, basename(files), TRUE)]
  unlink(file.path(crate, gone))
  emptied <- setdiff(top[inside], sub("/.*", "", setdiff(files, gone)))
  unlink(file.path(crate, emptied), recursive = TRUE)
  sums <- file.path(crate, ".cargo-checksum.json")
  x <- jsonlite::fromJSON(sums, simplifyVector = FALSE)
  x[["files"]] <- x[["files"]][setdiff(names(x[["files"]]), gone)]
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"), sums)
  length(gone)
}

dir <- tempfile("vendor")
dir.create(dir)
owd <- setwd(dir)
run(paste("tar xf", shQuote(archive)))
before <- file.size(archive)
n <- sum(vapply(list.dirs("vendor", recursive = FALSE), trim, 0L))
# COPYFILE_DISABLE keeps macOS tar from storing AppleDouble files, and
# --no-xattrs the extended attributes, which `untar()` of R does not read.
run(paste(
  "COPYFILE_DISABLE=1 tar --no-xattrs -cf vendor.tar vendor && xz -9 -c vendor.tar >",
  shQuote(archive)
))
setwd(owd)
unlink(dir, recursive = TRUE)
message(sprintf(
  "%s files left src/rust/vendor.tar.xz: %s B, from %s B.",
  format(n, big.mark = ","),
  format(file.size(archive), big.mark = ","),
  format(before, big.mark = ",")
))
