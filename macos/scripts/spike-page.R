# The spike's fixed page (M0): R8's HTML print of two ravens with the
# stylesheet of the rtemis themes, and the two files it describes, written
# under the directory given. M4 replaces it with the page of the core.
# Usage: Rscript scripts/spike-page.R <out-dir>
# spec: R8/quicklook#milestones

suppressMessages(library(R8))
out <- commandArgs(TRUE)[1]
dir.create(file.path(out, "files"), recursive = TRUE, showWarnings = FALSE)
set.seed(1)
x <- r8to_raven(iris, verbosity = 0L)
r8write(x, file.path(out, "files", "iris.r8d"))
w <- as.data.frame(matrix(round(rnorm(40 * 30), 2), ncol = 40))
r8write(r8to_raven(w, verbosity = 0L), file.path(out, "files", "wide.r8d"))
options(width = 200)
html <- format(x, output_type = "html", html_style = "classes")
html_w <- format(r8to_raven(w, verbosity = 0L), output_type = "html", html_style = "classes")
css <- r8css()
writeLines(c(
  "<!DOCTYPE html><html><head><meta charset=\"utf-8\">",
  "<style>", css,
  "body{margin:16px;font:13px -apple-system,sans-serif}",
  # A monospace font with the box-drawing characters at the advance of every
  # other character: WebKit's default, Courier, has none of them, and their
  # glyphs from another font shift each line of a grid's rules.
  "pre.r8{font-family:ui-monospace,Menlo,Monaco,monospace}",
  ".appearance::after{content:'appearance: light'}",
  "@media (prefers-color-scheme: dark){body{background:#1e1e1e;color:#ddd}.appearance::after{content:'appearance: dark'}}",
  "pre{overflow-x:auto}",
  "</style></head><body>",
  "<p><b>R8 Quick Look spike (M0)</b>: a fixed page. <span class=\"appearance\"></span></p>",
  "<p>Read iris.r8d as a raven: 150 rows x 5 columns.</p>",
  html, "<p>A wide table, to scroll:</p>", html_w,
  "</body></html>"), file.path(out, "page.html"))
