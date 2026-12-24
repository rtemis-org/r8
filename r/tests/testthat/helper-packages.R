# helper-packages.R
# ::R8::
# 2026- EDG rtemis.org

# The tests that install packages (test-15x, and the scenarios of packages) run when
# R8_PACKAGE_TESTS is set (`just test-packages`): the installation takes
# minutes, and uses the installed R8.

run_r <- function(lib, code) {
  script <- tempfile(fileext = ".R")
  writeLines(
    c(
      sprintf(
        ".libPaths(c(%s, .libPaths()))",
        paste(deparse(lib), collapse = "")
      ),
      R_STORED,
      code
    ),
    script
  )
  # R_LIBS reaches the worker processes that mirai and future start.
  libs <- paste(c(lib, .libPaths()), collapse = .Platform$path.sep)
  suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    script,
    stdout = TRUE,
    stderr = TRUE,
    env = paste0("R_LIBS=", libs)
  ))
}

# The library of the installed test packages, made once per run of this file,
# and the copies of their sources that this process built. `R8_TEST_PACKAGES`
# names a library that holds the packages, installed once for several runs beside
# each other: each run takes a copy, which its tests can change.
.test_packages <- new.env(parent = emptyenv())

# Copies the source of the test package `p` into `to` without its Rust code,
# which its Makevars reads in this checkout, and without built files: R
# processes beside each other build each their own copy, since two that link one
# `src` directory break each other's library.
copy_package <- function(p, to) {
  from <- test_path("packages", p)
  files <- list.files(from, recursive = TRUE)
  files <- files[!grepl("^src/(rust/|.*[.](o|so|dll)$)", files)]
  for (d in unique(dirname(files))) {
    dir.create(file.path(to, p, d), recursive = TRUE, showWarnings = FALSE)
  }
  file.copy(file.path(from, files), file.path(to, p, files))
}

# The source of the test package `p` with its built library in `src`, as
# `r8document_rust()` reads a package: the copy of this process.
built_package <- function(p) {
  install_test_packages()
  file.path(.test_packages[["src"]], p)
}

install_test_packages <- function() {
  if (!is.null(.test_packages[["lib"]])) {
    return(.test_packages[["lib"]])
  }
  lib <- tempfile("r8lib")
  dir.create(lib)
  src <- tempfile("r8src")
  packages <- c("r8pkgA", "r8pkgB", "r8pkgAbi", "r8pkgR", "r8pkgS")
  for (p in packages) {
    copy_package(p, src)
  }
  installed <- Sys.getenv("R8_TEST_PACKAGES")
  if (nzchar(installed)) {
    copied <- file.copy(file.path(installed, packages), lib, recursive = TRUE)
    if (!all(copied)) {
      stop("R8_TEST_PACKAGES lacks ", toString(packages[!copied]))
    }
    for (p in c("r8pkgR", "r8pkgS")) {
      so <- paste0(p, .Platform[["dynlib.ext"]])
      file.copy(file.path(lib, p, "libs", so), file.path(src, p, "src"))
    }
    packages <- character()
  }
  # One installation at a time over the processes that share Cargo's build
  # directory: Cargo copies the static library again at each build, and a link
  # that another process begins meanwhile finds none. The lock ends with its
  # process; a system without either program installs without it.
  from <- normalizePath(test_path("packages"))
  shared <- Sys.getenv("R8_TARGET_DIR", dirname(tempdir()))
  dir.create(shared, recursive = TRUE, showWarnings = FALSE)
  file <- file.path(shared, "r8pkg.lock")
  tools <- Sys.which(c("flock", "lockf"))
  lock <- if (nzchar(tools[["flock"]])) {
    c(tools[["flock"]], file)
  } else if (nzchar(tools[["lockf"]])) {
    c(tools[["lockf"]], "-k", file)
  }
  for (p in packages) {
    command <- c(
      lock,
      file.path(R.home("bin"), "R"),
      c("CMD", "INSTALL", paste0("--library=", lib), file.path(src, p))
    )
    out <- system2(
      command[[1L]],
      command[-1L],
      stdout = TRUE,
      stderr = TRUE,
      env = paste0("R8_PACKAGES_DIR=", from)
    )
    if (!dir.exists(file.path(lib, p))) {
      stop(paste(out, collapse = "\n"))
    }
  }
  .test_packages[["src"]] <- src
  .test_packages[["lib"]] <- lib
  lib
}

# A library with a copy of the installed package `pkg` that imports nothing,
# as a package does that names another one with `::` only.
without_imports <- function(lib, pkg) {
  alone <- tempfile("r8alone")
  dir.create(alone)
  file.copy(file.path(lib, pkg), alone, recursive = TRUE)
  path <- file.path(alone, pkg, "Meta", "nsInfo.rds")
  info <- readRDS(path)
  info[["imports"]] <- list()
  saveRDS(info, path)
  alone
}

# R8's pages of help: those of the source tree, whose package `load_all()` loads
# without installed help, or those of the installed package.
help_pages <- function() {
  root <- test_path("..", "..")
  if (dir.exists(file.path(root, "man"))) {
    tools::Rd_db(dir = root)
  } else {
    tools::Rd_db("R8")
  }
}
