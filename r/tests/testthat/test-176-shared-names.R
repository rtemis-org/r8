# test-176-shared-names.R
# ::R8::
# 2026- EDG rtemis.org

# The names that R8 shares with other packages: none of base R or of a
# recommended package, read from each package's NAMESPACE file without loading
# it, and each name of R8's help page "Names shared with other packages" an
# export of R8.
# spec: R8/raven#names-shared-with-other-packages

# The names among `names` that base R or a recommended package exports, as
# `pkg::name`: an export of the NAMESPACE file, or a name that one of its
# export patterns matches. Each package is read in the library that
# `installed.packages()` lists it in.
base_clashes <- function(names) {
  ip <- installed.packages(priority = c("base", "recommended"))
  ip <- ip[!duplicated(ip[, "Package"]), , drop = FALSE]
  clashes <- character()
  for (i in seq_len(nrow(ip))) {
    p <- ip[[i, "Package"]]
    if (identical(p, "base")) {
      theirs <- ls(baseenv(), all.names = TRUE)
      patterns <- character()
    } else {
      ns <- parseNamespaceFile(p, ip[[i, "LibPath"]])
      theirs <- ns[["exports"]]
      patterns <- ns[["exportPatterns"]]
    }
    shared <- names[
      names %in% theirs | Reduce(`|`, lapply(patterns, grepl, x = names), FALSE)
    ]
    if (length(shared) > 0L) {
      clashes <- c(clashes, paste0(p, "::", shared))
    }
  }
  clashes
}

test_that("R8 exports no name of base R or of a recommended package", {
  # The check finds a name of base R, of a recommended package, and of an
  # export pattern.
  expect_identical(
    sort(base_clashes(c("drop", "filter", "lme", "tclvalue", "r8select"))),
    c("base::drop", "nlme::lme", "stats::filter", "tcltk::tclvalue")
  )
  expect_identical(base_clashes(getNamespaceExports("R8")), character())
})

test_that("each name of the help page of shared names is an export of R8", {
  # The page in the source tree, or in the installed package.
  path <- test_path("..", "..", "man", "R8-shared-names.Rd")
  rd <- if (file.exists(path)) {
    tools::parse_Rd(path)
  } else {
    tools::Rd_db("R8")[["R8-shared-names.Rd"]]
  }
  skip_if(is.null(rd), "the help page of shared names is not installed")
  text <- paste(capture.output(tools::Rd2txt(rd)), collapse = "\n")
  named <- unique(regmatches(
    text,
    gregexpr("R8::[A-Za-z_][A-Za-z0-9_.]*", text)
  )[[1L]])
  expect_true(length(named) >= 10L)
  expect_true(all(sub("^R8::", "", named) %in% getNamespaceExports("R8")))
})
