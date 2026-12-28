# test-133-integrate.R
# ::R8::
# 2026- EDG rtemis.org

# The text of values in documents and notebooks: knitr, repr, and pillar.

# Runs `code` with knitr's pandoc target set to `to`.
with_pandoc_to <- function(to, code) {
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  knitr::opts_knit$set(rmarkdown.pandoc.to = to)
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  code
}

gbm_integrate <- function() {
  declare_in(
    "demo",
    new_struct("GBMI", fields = list(n_trees = type_integer()))
  )
}

test_that("knitr receives html, inline markdown, or plain text by target", {
  skip_if_not_installed("knitr")
  GBM <- gbm_integrate()
  x <- GBM(n_trees = 500L)
  html <- with_pandoc_to("html", knit_print.r8_value(x))
  expect_s3_class(html, "knit_asis")
  expect_match(
    html,
    "```{=html}\n<pre class=\"r8\" style=\"line-height:normal;white-space:pre;overflow-x:auto\">",
    fixed = TRUE
  )
  expect_match(html, "r8-type_name", fixed = TRUE)
  inline <- knit_print.r8_value(x, inline = TRUE)
  # Inline code shows the one-line text, `format_line()`, as a code span.
  expect_identical(as.character(inline), "`<demo::GBMI> n_trees = 500`")
  expect_output(with_pandoc_to("gfm", knit_print.r8_value(x)), "n_trees: 500")
  t <- r8text("a", r8span("b", "strong"))
  expect_match(
    with_pandoc_to("html", knit_print.r8_text(t)),
    "r8-strong",
    fixed = TRUE
  )
  expect_identical(as.character(knit_print.r8_text(t, inline = TRUE)), "a**b**")
})

test_that("a Print impl's text reaches documents and notebooks", {
  GBM <- declare_in(
    "demo",
    new_struct("GBMP", fields = list(n_trees = type_integer()))
  )
  declare_in(
    "demo",
    impl(
      Print,
      target = GBM,
      methods = list(print = function(x, ...) {
        r8text(
          r8span("GBM", "highlight"),
          " in ",
          r8setting(key = "output_type", verbosity = 0L)
        )
      })
    )
  )
  x <- GBM(n_trees = 1L)
  expect_match(
    repr_html.r8_value(x),
    "r8-user_text\">html</span>",
    fixed = TRUE
  )
  expect_identical(repr_text.r8_value(x), "GBM in plain")
  # Inline code shows the one-line text, not the Print impl's.
  expect_identical(
    as.character(knit_print.r8_value(x, inline = TRUE)),
    "`<demo::GBMP> n_trees = 1`"
  )
  Cat <- declare_in(
    "demo",
    new_struct("GBMC", fields = list(n_trees = type_integer()))
  )
  declare_in(
    "demo",
    impl(
      Print,
      target = Cat,
      methods = list(print = function(x, ...) cat("trees:", x$n_trees, "\n"))
    )
  )
  y <- Cat(n_trees = 2L)
  expect_silent(out <- repr_text.r8_value(y))
  expect_identical(out, "trees: 2 ")
})

test_that("repr gives html and plain text, and pillar the one-line text", {
  GBM <- gbm_integrate()
  x <- GBM(n_trees = 500L)
  expect_match(
    repr_html.r8_value(x),
    "^<pre class=\"r8\" style=\"line-height:normal;white-space:pre;overflow-x:auto\">"
  )
  expect_identical(repr_text.r8_value(x), "<demo::GBMI>\n  n_trees: 500")
  expect_identical(repr_text.r8_text(r8text("a")), "a")
  # pillar writes the brackets; the narrow form keeps the type and the count.
  expect_identical(
    obj_sum.r8_value(x),
    structure("demo::GBMI n_trees = 500", short = "demo::GBMI 1 field")
  )
  Named <- declare_in(
    "demo",
    new_struct("GBMD", fields = list(n_trees = type_integer()))
  )
  declare_in(
    "demo",
    impl(
      Display,
      target = Named,
      methods = list(format = function(x, ...) paste0("GBM(", x$n_trees, ")"))
    )
  )
  # An impl of `format` alone leaves the one-line text to the core.
  expect_identical(
    as.character(obj_sum.r8_value(Named(n_trees = 3L))),
    "demo::GBMD n_trees = 3"
  )
  Lined <- declare_in(
    "demo",
    new_struct("GBML", fields = list(n_trees = type_integer()))
  )
  declare_in("demo", {
    implement(format, Lined) <- function(x, ...) paste("GBM of", x$n_trees)
    implement(format_line, Lined) <- function(x, ...) {
      paste0("GBM(", x$n_trees, ")")
    }
  })
  y <- Lined(n_trees = 3L)
  expect_identical(as.character(obj_sum.r8_value(y)), "GBM(3)")
  expect_identical(
    as.character(knit_print.r8_value(y, inline = TRUE)),
    "`GBM(3)`"
  )
  skip_if_not_installed("pillar")
  shaft <- pillar::pillar_shaft(list(x, y))
  expect_match(
    format(shaft, width = 30L),
    "<demo::GBMI n_trees = 500>",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    format(shaft, width = 30L),
    "<GBM(3)>",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    format(shaft, width = 20L),
    "<demo::GBMI 1 field>",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("the classes mode marks spans by class, styled by r8css()", {
  GBM <- gbm_integrate()
  x <- GBM(n_trees = 500L)
  classes <- format(x, output_type = "html", html_style = "classes")
  expect_false(any(grepl("style=", classes, fixed = TRUE)))
  expect_match(classes[[1L]], "^<pre class=\"r8\"><span")
  expect_match(
    classes[[1L]],
    "<span class=\"r8-type_name\">GBMI</span>",
    fixed = TRUE
  )
  op <- options(r8.html_style = "classes")
  on.exit(options(op))
  expect_identical(format(x, output_type = "html"), classes)
  options(op)
  e <- expect_error(
    format(x, html_style = "classes"),
    class = "r8_error_value_problems_argument"
  )
  expect_match(
    conditionMessage(e),
    "`html_style` and `output_type` violate a cross-argument rule.",
    fixed = TRUE
  )
  expect_error(
    format(x, output_type = "html", html_style = "css"),
    class = "r8_error_value_problems_argument"
  )
  css <- r8css()
  expect_match(
    css,
    "^pre\\.r8 \\{ line-height:normal;white-space:pre;overflow-x:auto \\}\n"
  )
  expect_match(
    css,
    ".r8 .r8-bracket { color:var(--r8-bracket,#6CA3A0) }",
    fixed = TRUE
  )
  expect_match(
    css,
    "@media (prefers-color-scheme: light) {\n  .r8 .r8-bracket { color:var(--r8-bracket,#0F6A66) }",
    fixed = TRUE
  )
  expect_match(css, "@media (prefers-color-scheme: dark) {", fixed = TRUE)
  custom <- r8css(
    theme = r8theme(bracket = list(color = "#FF0000")),
    style_element = TRUE
  )
  expect_match(custom, "^<style>\n")
  expect_match(
    custom,
    ".r8 .r8-bracket { color:var(--r8-bracket,#FF0000) }",
    fixed = TRUE
  )
  expect_false(grepl("  .r8 .r8-bracket", custom, fixed = TRUE))
  expect_match(
    custom,
    "  .r8 .r8-variant { color:var(--r8-variant,#0F6A66) }",
    fixed = TRUE
  )
  expect_error(r8css(theme = list()), class = "r8_error_not_theme")
})

test_that("repr dispatches to R8's methods once repr loads", {
  skip_if_not_installed("repr")
  GBM <- gbm_integrate()
  x <- GBM(n_trees = 500L)
  expect_identical(repr::repr_html(x), repr_html.r8_value(x))
  expect_identical(repr::repr_text(x), "<demo::GBMI>\n  n_trees: 500")
  expect_match(
    repr::repr_html(r8text("a")),
    "^<pre class=\"r8\" style=\"line-height:normal;white-space:pre;overflow-x:auto\">"
  )
})

test_that("a list with the class of a value shows that it is none", {
  x <- structure(list(), class = c("hc14::A", "r8_value"))
  text <- strsplit(r8_not_value_text(), "\n", fixed = TRUE)[[1L]][[1L]]
  expect_match(repr_text.r8_value(x), text, fixed = TRUE)
  expect_match(repr_html.r8_value(x), "^<pre class=\"r8\"")
  expect_type(obj_sum.r8_value(x), "character")
  skip_if_not_installed("knitr")
  expect_no_error(with_pandoc_to("html", knit_print.r8_value(x)))
})
