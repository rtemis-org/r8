# charts.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Writes the numbers that rtemis.draw draws of one small table, the data set
# `aml` of R's package survival, which the tests of the charts of `rtemis-r8`
# read, so that a chart has the same numbers in both. A line holds the chart, the
# group, the quantity, and its values. Needs the packages rtemis.draw,
# survival, and mgcv; the curves of a scatter need rtemis.draw at its commit
# ae17449 or a later one, whose bands are pointwise 95% intervals. Run from the repository root:
#   Rscript bench/charts.R

out <- "rust/crates/rtemis-r8/src/table/owned/chart/rtemis_draw.tsv"
aml <- survival::aml
version <- function(package) paste(package, utils::packageVersion(package))
lines <- paste(
  "#",
  paste(c(R.version.string, version("rtemis.draw"), version("survival"), version("mgcv")),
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

# The curves of the times against the rows and of the events against the times, at
# every 20th of their 200 places.
at <- seq(1L, 200L, by = 20L)
drawn <- function(name, y, fit, fit_params = NULL) {
  chart <- rtemis.draw::draw_scatter(aml[["time"]], y, fit = fit, fit_params = fit_params)
  data <- jsonlite::fromJSON(chart[["x"]][["build"]][["data"]], simplifyDataFrame = FALSE)
  curve <- data[["fits"]][[1L]]
  for (quantity in c("x", "fitted", "lower", "upper")) {
    add("scatter", name, quantity, curve[[quantity]][at])
  }
}
drawn("glm", seq_len(nrow(aml)), "glm")
drawn("gam", seq_len(nrow(aml)), "gam")
drawn("logistic", as.integer(aml[["status"]]), "glm", list(family = "binomial"))
drawn("logistic_gam", as.integer(aml[["status"]]), "gam", list(family = "binomial"))
drawn("poisson_gam", seq_len(nrow(aml)), "gam", list(family = "poisson"))

# The correlations of the times, the events, and the arms, by row.
arms <- cbind(time = aml[["time"]], status = aml[["status"]], arm = as.integer(aml[["x"]]))
heatmap <- rtemis.draw::draw_heatmap(stats::cor(arms))
data <- jsonlite::fromJSON(heatmap[["x"]][["build"]][["data"]], simplifyDataFrame = FALSE)
add("heatmap", "all", "values", as.vector(t(data[["values"]])))

# The densities of the times of each arm, at every 20th of their 512 places.
density <- rtemis.draw::draw_density(aml[["time"]], group = aml[["x"]])
data <- jsonlite::fromJSON(density[["x"]][["build"]][["data"]], simplifyDataFrame = FALSE)
at <- seq(1L, 512L, by = 20L)
for (sample in data[["samples"]]) {
  # The name of a sample is that of the column and that of the group.
  arm <- levels(aml[["x"]])[vapply(levels(aml[["x"]]), endsWith, logical(1L), x = sample[["name"]])]
  add("density", arm, "x", sample[["x"]][at])
  add("density", arm, "y", sample[["y"]][at])
}

# The outlines of the violins of the times of each arm, at every 20th of their 512 places.
request <- rtemis.draw:::boxplot_option(aml["time"], group = aml[["x"]], geometry = "violin")
for (cell in jsonlite::fromJSON(request@data, simplifyDataFrame = FALSE)[["cells"]]) {
  profile <- cell[["profile"]]
  add("violin", cell[["level"]], "position", unlist(profile[["position"]])[at])
  add("violin", cell[["level"]], "width", unlist(profile[["width"]])[at])
}

writeLines(lines, out)
