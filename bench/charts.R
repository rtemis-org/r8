# charts.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Writes the numbers that rtemis.draw draws of one small table, the data set
# `aml` of R's package survival, which the tests of the charts of `rtemis-r8`
# read, so that a chart has the same numbers in both. A line holds the chart, the
# group, the quantity, and its values. Needs the packages rtemis.draw and
# survival. Run from the repository root:
#   Rscript bench/charts.R

out <- "rust/crates/rtemis-r8/src/table/owned/chart/rtemis_draw.tsv"
aml <- survival::aml
version <- function(package) paste(package, utils::packageVersion(package))
lines <- paste(
  "#",
  paste(c(R.version.string, version("rtemis.draw"), version("survival")),
    collapse = ", "
  )
)
add <- function(chart, group, quantity, values) {
  values <- ifelse(is.na(values), "missing", format(values, digits = 17L, trim = TRUE))
  lines <<- c(lines, paste(c(chart, group, quantity, values), collapse = "\t"))
}

request <- rtemis.draw:::boxplot_option(
  aml["time"],
  group = aml[["x"]],
  boxpoints = "outliers",
  mean_marker = TRUE
)
for (cell in jsonlite::fromJSON(request@data, simplifyDataFrame = FALSE)[["cells"]]) {
  add("boxplot", cell[["level"]], "stats", unlist(cell[["stats"]]))
  add("boxplot", cell[["level"]], "mean", cell[["mean"]])
  points <- vapply(cell[["points"]], function(p) p[["value"]], numeric(1L))
  add("boxplot", cell[["level"]], "points", points)
}

fit <- survival::survfit(survival::Surv(time, status) ~ x, data = aml)
curves <- rtemis.draw:::survfit_data(fit)[["curves"]]
curves[["group"]] <- sub("^x=", "", curves[["group"]])
for (group in unique(curves[["group"]])) {
  curve <- curves[curves[["group"]] == group, ]
  for (quantity in c("time", "survival", "lower", "upper", "n_censor", "n_risk")) {
    add("survival", group, quantity, curve[[quantity]])
  }
}

# The part of the rows with the event at each time, in the order of their first rows.
line <- rtemis.draw::draw_line(aml[["time"]], list(y = aml[["status"]]), aggregate = "mean")
columns <- jsonlite::fromJSON(line[["x"]][["build"]][["data"]])[["columns"]]
add("line", "all", "x", columns[[1L]])
add("line", "all", "y", columns[["y"]])

writeLines(lines, out)
