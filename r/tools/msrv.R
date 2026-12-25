# msrv.R
# ::R8::
# 2026- EDG rtemis.org

# Checks that cargo and rustc are installed and that rustc meets the minimum
# version in the SystemRequirements field of DESCRIPTION, and reports both
# versions in the installation log.

desc <- read.dcf("DESCRIPTION")

if (!"SystemRequirements" %in% colnames(desc)) {
  fmt <- c(
    "`SystemRequirements` not found in `DESCRIPTION`.",
    "Please specify `SystemRequirements: Cargo (Rust's package manager), rustc`"
  )
  stop(paste(fmt, collapse = "\n"))
}

sysreqs <- desc[, "SystemRequirements"]

# SystemRequirements names both cargo and rustc.
if (!grepl("cargo", sysreqs, ignore.case = TRUE)) {
  stop(
    "You must specify `Cargo (Rust's package manager)` in your `SystemRequirements`"
  )
}

if (!grepl("rustc", sysreqs, ignore.case = TRUE)) {
  stop(
    "You must specify `Cargo (Rust's package manager), rustc` in your `SystemRequirements`"
  )
}

parts <- strsplit(sysreqs, ", ")[[1]]

# The rustc entry, which carries the minimum version.
rustc_ver <- parts[grepl("rustc", parts)]

# Messages for a missing cargo or rustc.
no_cargo_msg <- c(
  "----------------------- [CARGO NOT FOUND]--------------------------",
  "The 'cargo' command was not found on the PATH. Please install Cargo",
  "from: https://www.rust-lang.org/tools/install",
  "",
  "Alternatively, you may install Cargo from your OS package manager:",
  " - Debian/Ubuntu: apt-get install cargo",
  " - Fedora/CentOS: dnf install cargo",
  " - macOS: brew install rust",
  "-------------------------------------------------------------------"
)

no_rustc_msg <- c(
  "----------------------- [RUST NOT FOUND]---------------------------",
  "The 'rustc' compiler was not found on the PATH. Please install",
  paste(rustc_ver, "or higher from:"),
  "https://www.rust-lang.org/tools/install",
  "",
  "Alternatively, you may install Rust from your OS package manager:",
  " - Debian/Ubuntu: apt-get install rustc",
  " - Fedora/CentOS: dnf install rustc",
  " - macOS: brew install rust",
  "-------------------------------------------------------------------"
)

# ~/.cargo/bin, the rustup installation directory, is searched as well.
new_path <- paste0(
  Sys.getenv("PATH"),
  ":",
  paste0(Sys.getenv("HOME"), "/.cargo/bin")
)

Sys.setenv("PATH" = new_path)

rustc_version <- tryCatch(
  system("rustc --version", intern = TRUE),
  error = function(e) {
    stop(paste(no_rustc_msg, collapse = "\n"))
  }
)

cargo_version <- tryCatch(
  system("cargo --version", intern = TRUE),
  error = function(e) {
    stop(paste(no_cargo_msg, collapse = "\n"))
  }
)

# Version number in a string, or NA.
extract_semver <- function(ver) {
  if (grepl("\\d+\\.\\d+(\\.\\d+)?", ver)) {
    sub(".*?(\\d+\\.\\d+(\\.\\d+)?).*", "\\1", ver)
  } else {
    NA
  }
}

msrv <- extract_semver(rustc_ver)

current_rust_version <- extract_semver(rustc_version)

# compareVersion() returns 1 when the minimum is newer than the installed rustc.
if (!is.na(msrv)) {
  is_msrv <- utils::compareVersion(msrv, current_rust_version)
  if (is_msrv == 1) {
    fmt <- paste0(
      "\n------------------ [UNSUPPORTED RUST VERSION]------------------\n",
      "- Minimum supported Rust version is %s.\n",
      "- Installed Rust version is %s.\n",
      "---------------------------------------------------------------"
    )
    stop(sprintf(fmt, msrv, current_rust_version))
  }
}

# From Rust 1.101, the target `*-windows-gnu` keeps thread-local variables in the
# storage of Windows itself, which the GNU linker writes correctly from Binutils
# 2.44 (https://github.com/rust-lang/rust/pull/159021). A library linked by an
# earlier one, such as 2.43.1 of Rtools45, crashes when R loads it. The result is
# the message that refuses the two versions, or NULL.
linker_refusal <- function(rust, ld) {
  if (
    is.na(rust) ||
      is.na(ld) ||
      utils::compareVersion(rust, "1.101.0") < 0 ||
      utils::compareVersion(ld, "2.44") >= 0
  ) {
    return(NULL)
  }
  paste(
    c(
      "",
      "------------------ [UNSUPPORTED RUST VERSION]------------------",
      paste0(
        "- Rust must be earlier than 1.101 with this Rtools, not ",
        rust,
        "."
      ),
      "- Rust 1.101 and later need the linker of GNU Binutils 2.44 or later,",
      paste0(
        "  and Rtools has ",
        ld,
        ". R would crash when it loads the package."
      ),
      "- Install Rust 1.100.1 beside your version, in a terminal:",
      "    rustup toolchain install 1.100.1 --target x86_64-pc-windows-gnu",
      "- Then select it in R, and install the package again:",
      "    Sys.setenv(RUSTUP_TOOLCHAIN = \"1.100.1\")",
      "---------------------------------------------------------------"
    ),
    collapse = "\n"
  )
}

# The version of the GNU linker that gcc calls, or NA for another linker.
gnu_ld_version <- function() {
  tryCatch(
    {
      ld <- system2("gcc", "-print-prog-name=ld", stdout = TRUE)[[1L]]
      line <- system2(ld, "--version", stdout = TRUE)[[1L]]
      if (startsWith(line, "GNU ld")) {
        sub(".*\\s(\\d+\\.\\d+(\\.\\d+)*).*", "\\1", line)
      } else {
        NA_character_
      }
    },
    error = function(e) NA_character_
  )
}

if (.Platform[["OS.type"]] == "windows") {
  refusal <- linker_refusal(current_rust_version, gnu_ld_version())
  if (!is.null(refusal)) {
    stop(refusal, call. = FALSE)
  }
}

# The versions appear in the installation log, as CRAN requests.
versions_fmt <- "Using %s\nUsing %s"
message(sprintf(versions_fmt, cargo_version, rustc_version))
