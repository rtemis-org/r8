# fits.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Writes the curves of R's stats::glm() and of mgcv::gam(), with their pointwise
# 95% confidence bands, which the tests of the fits of `rtemis-r8` read. The
# points are drawn here with a fixed seed. A line holds the model, the family,
# the name of the points, the quantity, and its values: `x` and `y` of the
# points, then `fitted`, `lower`, and `upper` at 9 places over the range of `x`,
# and `rsq`.
#
# In `ties`, mgcv ends its search with the warning "Fitting terminated with step
# failure", at a gradient of 1e-8 where `conv.tol` asks for 1e-10. In `straight`,
# it ends at a penalty of 1e12, where the criterion is flat and a larger penalty
# is as likely, so the tests compare the curves and the bands and no penalty.
# Needs the package mgcv. Run from the repository root:
#   Rscript bench/fits.R

out <- "rust/crates/rtemis-r8/src/table/chart/fits_of_r.tsv"
lines <- paste0(
  "# ", R.version.string, ", mgcv ", utils::packageVersion("mgcv")
)
add <- function(of, quantity, values) {
  values <- format(values, digits = 17L, trim = TRUE)
  lines <<- c(lines, paste(c(of, quantity, values), collapse = "\t"))
}
curve <- function(model, family, name, x, y) {
  data <- data.frame(x = x, y = y)
  fit <- if (model == "glm") {
    stats::glm(y ~ x, family = family, data = data, control = list(epsilon = 1e-14, maxit = 100))
  } else {
    mgcv::gam(
      y ~ s(x, bs = "cr", k = 10),
      family = family, data = data, method = "REML",
      control = list(epsilon = 1e-12, newton = list(conv.tol = 1e-10))
    )
  }
  at <- data.frame(x = seq(min(x), max(x), length.out = 9L))
  p <- stats::predict(fit, at, type = "link", se.fit = TRUE)
  inverse <- stats::family(fit)[["linkinv"]]
  times <- if (family == "gaussian") stats::qt(0.975, fit[["df.residual"]]) else stats::qnorm(0.975)
  of <- c(model, family, name)
  add(of, "x", x)
  add(of, "y", y)
  add(of, "fitted", inverse(p[["fit"]]))
  add(of, "lower", inverse(p[["fit"]] - times * p[["se.fit"]]))
  add(of, "upper", inverse(p[["fit"]] + times * p[["se.fit"]]))
  if (family == "gaussian") {
    residual <- stats::residuals(fit, type = "response")
    add(of, "rsq", 1 - sum(residual^2) / sum((y - mean(y))^2))
    add(of, "degrees", fit[["df.residual"]])
  }
}

set.seed(2026L)
x <- round(stats::runif(40L, 0, 10), 3L)
noise <- round(stats::rnorm(40L, sd = 0.3), 3L)
ties <- rep(1:12, length.out = 40L)
few <- c(1, 2, 4, 5, 7, 8, 11, 13, 17, 20)
year <- 1.7e12 + x * 1e9
for (model in c("glm", "gam")) {
  curve(model, "gaussian", "straight", x, 2 + 0.5 * x + noise)
  curve(model, "gaussian", "wave", x, sin(x) + noise)
  curve(model, "gaussian", "saturation", x, 5 * x / (1 + x) + noise)
  curve(model, "gaussian", "step", x, (x > 5) + noise)
  curve(model, "gaussian", "ties", ties, log(ties) + noise)
  curve(model, "gaussian", "ten", few, sqrt(few) + noise[1:10])
  curve(model, "gaussian", "large", year, 1e6 + sin(x) + noise)
}
event <- as.integer(stats::runif(40L) < stats::plogis(0.6 * x - 3))
count <- stats::rpois(40L, exp(0.2 * x))
for (model in c("glm", "gam")) {
  curve(model, "binomial", "event", x, event)
  curve(model, "binomial", "large", year, event)
  curve(model, "poisson", "count", x, count)
  curve(model, "poisson", "zeros", x, count * (x > 4))
}
# Outcomes and counts whose curves bend.
many <- round(stats::runif(300L, 0, 10), 3L)
curve("gam", "binomial", "bent", many, as.integer(stats::runif(300L) < stats::plogis(2 * sin(many))))
curve("gam", "poisson", "bent", many, stats::rpois(300L, exp(1 + sin(many))))
curve("gam", "poisson", "high", many, stats::rpois(300L, 1e4 * exp(sin(many) / 5)))

for (df in c(0.7, 1, 2.5, 8, 37.4, 499, 501, 1e6)) {
  add(c("t", "quantile", format(df)), "0.975", stats::qt(0.975, df))
}
writeLines(lines, out)
