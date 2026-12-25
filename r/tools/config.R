# config.R
# ::R8::
# 2026- EDG rtemis.org

# Writes src/Makevars (or src/Makevars.win) from its template, replacing each
# @PLACEHOLDER@ with the value of the corresponding variable whose name starts
# with `.` (for example @CRAN_FLAGS@ with `.cran_flags`).

# Checks the Rust toolchain against SystemRequirements.
source("tools/msrv.R")

# Build mode from the DEBUG and NOT_CRAN environment variables.
env_debug <- Sys.getenv("DEBUG")
env_not_cran <- Sys.getenv("NOT_CRAN")

# Vendored crates enable an offline build.
vendor_exists <- file.exists("src/rust/vendor.tar.xz")

is_not_cran <- env_not_cran != ""
is_debug <- env_debug != ""

if (is_debug) {
  # A debug build is never a CRAN build; CRAN builds use the release profile.
  is_not_cran <- TRUE
  message("Creating DEBUG build.")
}

if (!is_not_cran) {
  message("Building for CRAN.")
}

# CRAN builds (NOT_CRAN unset) with vendored crates run offline on at most two
# jobs.
.cran_flags <- ifelse(
  !is_not_cran && vendor_exists,
  "-j 2 --offline",
  ""
)

# R8_CRATES_PATH, when set, points to the `crates` directory of an r8
# checkout (for example /path/to/r8/rust/crates). Cargo then builds `rtemis-r8` and
# `rtemis-r8-io` from that source in place of the crates.io releases named in
# Cargo.toml, and the path dependency `rtemis-r8-parser` of `rtemis-r8` from
# the same checkout. The justfile sets it to the checkout that holds this
# package; CRAN builds leave it unset.
crates_path <- Sys.getenv("R8_CRATES_PATH")
.cargo_config <- if (nzchar(crates_path)) {
  crates_path <- normalizePath(crates_path, winslash = "/", mustWork = TRUE)
  message("Using the rtemis-r8 crates at ", crates_path, ".")
  paste(
    sprintf(
      "--config 'patch.crates-io.%s.path=\"%s/%s\"'",
      c("rtemis-r8", "rtemis-r8-io"),
      crates_path,
      c("rtemis-r8", "rtemis-r8-io")
    ),
    collapse = " "
  )
} else {
  ""
}

# With local crates, the Makevars run each cargo command through
# tools/cargo-locked.sh, which saves Cargo.lock before the command and restores
# it after, while holding the lock directory src/rust/.cargo-lock.d, so that
# builds running at the same time take turns. The patch rewrites the lock's
# entries of those crates without their crates.io source.
.locked <- ifelse(
  nzchar(.cargo_config),
  "sh ../tools/cargo-locked.sh rust ",
  ""
)

# R8_ORACLE, when set, builds the differential oracle (src/rust/src/oracle.rs)
# that the tests compare in-place construction with. The `document` binary
# builds without it, so R/extendr-wrappers.R is the same in every build.
# R8_ALLOC_STATS, when set, builds the counting allocator
# (src/rust/src/alloc.rs) that the memory rows of the benchmark read through
# r8_alloc_stats(). R8_UNCHECKED, when set, builds R8 whose checks of values
# report no problem (src/rust/src/checks.rs), which the table benchmark compares
# with the checked build to give the time of the checks. R8_NO_PARQUET, when
# set, leaves out Parquet (the feature `parquet`), whose crates take much of a
# build.
.feature_list <- c(
  if (nzchar(Sys.getenv("R8_ORACLE"))) "oracle",
  if (nzchar(Sys.getenv("R8_ALLOC_STATS"))) "alloc-stats",
  if (nzchar(Sys.getenv("R8_UNCHECKED"))) "unchecked"
)
no_parquet <- nzchar(Sys.getenv("R8_NO_PARQUET"))
.features <- paste(
  c(
    if (no_parquet) "--no-default-features",
    if (length(.feature_list)) {
      paste0("--features ", paste(.feature_list, collapse = ","))
    }
  ),
  collapse = " "
)
if (no_parquet) {
  message("Building without Parquet.")
}
if ("oracle" %in% .feature_list) {
  message("Building with the differential oracle.")
}
if ("alloc-stats" %in% .feature_list) {
  message("Building with the counting allocator.")
}
if ("unchecked" %in% .feature_list) {
  message("Building without checks of values, for the table benchmark.")
}

# R8_TARGET_DIR, when set on a Unix build, is the Cargo target directory,
# outside the package directory: an installer that copies the package directory
# (pak::local_install()) copies no build cache, and the cache persists between
# builds. The justfile sets it. Unset, as on CRAN, the target directory is
# src/rust/target, which a release build removes after linking.
target_dir <- if (.Platform[["OS.type"]] == "unix") {
  Sys.getenv("R8_TARGET_DIR")
} else {
  ""
}
.target_dir <- if (nzchar(target_dir)) {
  normalizePath(target_dir, winslash = "/", mustWork = FALSE)
} else {
  "./rust/target"
}

# DEBUG selects the dev profile; otherwise the release profile.
.profile <- ifelse(is_debug, "", "--release")
.clean_targets <- ifelse(is_debug || nzchar(target_dir), "", "$(TARGET_DIR)")
# `make clean` (R CMD INSTALL --preclean) removes the target directory only
# when it is the package's own src/rust/target.
.clean_target_dir <- ifelse(nzchar(target_dir), "", "$(TARGET_DIR)")

# Target triple of webR.
webr_target <- "wasm32-unknown-emscripten"

# TRUE when R runs as webR.
is_wasm <- identical(R.version$platform, webr_target)

if (is_wasm) {
  message("Building for WebR")
}

# Library directory under the target directory: [<webR target>/]<debug|release>,
# for @LIBDIR@.
target_libpath <- if (is_wasm) "wasm32-unknown-emscripten" else NULL
cfg <- if (is_debug) "debug" else "release"

.libdir <- paste(c(target_libpath, cfg), collapse = "/")

# @TARGET@: an explicit --target for webR builds only.
.target <- ifelse(is_wasm, paste0("--target=", webr_target), "")

# WebAssembly builds abort on panic, and compile the C code of crates, such as
# that of zstd-sys, as position-independent code: webR loads the package's
# library as a side module, and the crate `cc` passes no -fPIC for wasm32.
.panic_exports <- ifelse(
  is_wasm,
  paste0(
    "CARGO_PROFILE_DEV_PANIC=\"abort\" CARGO_PROFILE_RELEASE_PANIC=\"abort\" ",
    "CFLAGS_wasm32_unknown_emscripten=\"-fPIC\" "
  ),
  ""
)

# @MACOS_TARGET@: the oldest macOS that a release build's objects run on, which is
# the one that R is built for: `darwin23` of R's platform is macOS 14, and
# `darwin25` macOS 26. The linker warns of an object built for a newer macOS than
# the one it links for, and without MACOSX_DEPLOYMENT_TARGET the crate `cc` builds
# C code, such as that of zstd-sys, for the version of the SDK. A version that the
# environment sets stays. A debug build leaves the variable unset, as the cargo
# commands of the checks do, whose cache it shares, and so does a platform other
# than `darwin20`, macOS 11, and later.
darwin <- if (grepl("^darwin[0-9]+([.].*)?$", R.version[["os"]])) {
  as.integer(sub("^darwin([0-9]+).*$", "\\1", R.version[["os"]]))
} else {
  0L
}
.macos_target <- if (
  darwin < 20L || is_debug || nzchar(Sys.getenv("MACOSX_DEPLOYMENT_TARGET"))
) {
  ""
} else {
  sprintf(
    "MACOSX_DEPLOYMENT_TARGET=\"%d.0\" ",
    if (darwin < 25L) darwin - 9L else darwin + 1L
  )
}

# @RUN_DOCUMENT@: "yes" runs the `document` binary after the library build,
# which regenerates R/extendr-wrappers.R. Development builds (NOT_CRAN or
# DEBUG set) take "yes". CRAN builds (NOT_CRAN unset) take "no" and install the committed
# R/extendr-wrappers.R; the binary builds in the dev profile with other
# RUSTFLAGS, which recompiles every dependency, and its build scripts fail to
# run on win-builder (os error 193). webR builds take "no", because a binary
# cross-compiled to WebAssembly cannot run on the build host. A build without
# Parquet takes "no": the wrappers name every routine of the default build.
.run_document <- ifelse(is_wasm || !is_not_cran || no_parquet, "no", "yes")

# Template and output for the current platform.
is_windows <- .Platform[["OS.type"]] == "windows"

mv_fp <- ifelse(
  is_windows,
  "src/Makevars.win.in",
  "src/Makevars.in"
)

mv_ofp <- ifelse(
  is_windows,
  "src/Makevars.win",
  "src/Makevars"
)

# The output is rewritten on every configure run.
if (file.exists(mv_ofp)) {
  message("Cleaning previous `", mv_ofp, "`.")
  invisible(file.remove(mv_ofp))
}

mv_txt <- readLines(mv_fp)

new_txt <- gsub("@CRAN_FLAGS@", .cran_flags, mv_txt) |>
  gsub("@CARGO_CONFIG@", .cargo_config, x = _, fixed = TRUE) |>
  gsub("@FEATURES@", .features, x = _, fixed = TRUE) |>
  gsub("@TARGET_DIR@", .target_dir, x = _, fixed = TRUE) |>
  gsub("@PROFILE@", .profile, x = _) |>
  gsub("@CLEAN_TARGET_DIR@", .clean_target_dir, x = _, fixed = TRUE) |>
  gsub("@CLEAN_TARGET@", .clean_targets, x = _) |>
  gsub("@LIBDIR@", .libdir, x = _) |>
  gsub("@TARGET@", .target, x = _) |>
  gsub("@PANIC_EXPORTS@", .panic_exports, x = _) |>
  gsub("@MACOS_TARGET@", .macos_target, x = _, fixed = TRUE) |>
  gsub("@RUN_DOCUMENT@", .run_document, x = _, fixed = TRUE) |>
  gsub("@LOCKED@", .locked, x = _, fixed = TRUE)

message("Writing `", mv_ofp, "`.")
con <- file(mv_ofp, open = "wb")
writeLines(new_txt, con, sep = "\n")
close(con)

message("`tools/config.R` has finished.")
