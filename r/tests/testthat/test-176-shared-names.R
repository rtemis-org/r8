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
  expect_true(length(named) >= 9L)
  expect_true(all(sub("^R8::", "", named) %in% getNamespaceExports("R8")))
})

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

# The pages that help lists, by the topics that lead to each: the pages of
# R8 but those of the keyword `internal`.
help_topics <- function() {
  tag <- function(rd, name) {
    found <- Filter(function(x) identical(attr(x, "Rd_tag"), name), rd)
    vapply(found, function(x) paste(unlist(x), collapse = ""), "")
  }
  pages <- unclass(help_pages())
  internal <- vapply(
    pages,
    function(rd) "internal" %in% trimws(tag(rd, "\\keyword")),
    NA
  )
  lapply(pages[!internal], tag, name = "\\alias")
}

# The page of each topic of `topics`, `NA` for a topic without one.
page_of <- function(topics, pages) {
  vapply(
    topics,
    function(t) {
      names(pages)[vapply(pages, function(p) t %in% p, NA)][1L]
    },
    "",
    USE.NAMES = FALSE
  )
}

test_that("the help index by task names every page of R8 once", {
  pages <- help_topics()
  links <- function(x) {
    if (identical(attr(x, "Rd_tag"), "\\link")) {
      to <- attr(x, "Rd_option")
      topic <- if (is.null(to)) paste(unlist(x), collapse = "") else to
      return(sub("^=", "", as.character(topic)))
    }
    if (is.list(x)) unlist(lapply(x, links))
  }
  sections <- Filter(
    function(x) {
      identical(attr(x, "Rd_tag"), "\\section") &&
        identical(paste(unlist(x[[1L]]), collapse = ""), "Help by task")
    },
    help_pages()[["R8-package.Rd"]]
  )
  expect_length(sections, 1L)
  topics <- links(sections[[1L]][[2L]])
  found <- page_of(topics, pages)
  expect_identical(topics[is.na(found)], character())
  expect_identical(setdiff(names(pages), found), character())
  # Functions of one page stand beside each other.
  expect_identical(anyDuplicated(rle(found)[["values"]]), 0L)
  # The site's index has the same tasks and pages; the file is no part of the
  # built package.
  site <- test_path("..", "..", "_pkgdown.yml")
  skip_if_not(file.exists(site), "the source tree of R8")
  lines <- readLines(site)
  lines <- lines[-seq_len(match("reference:", lines))]
  tasks <- grep("^- title: ", lines, value = TRUE)
  items <- sub("^  - ", "", grep("^  - ", lines, value = TRUE))
  expect_identical(
    page_of(gsub("[\"`]", "", items), pages),
    unique(found)
  )
  text <- paste(unlist(sections[[1L]][[2L]]), collapse = "")
  for (task in sub("^- title: \"(.*)\"$", "\\1", tasks)) {
    expect_match(text, paste0(task, ":"), fixed = TRUE)
  }
})
