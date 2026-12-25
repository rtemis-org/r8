# words.R
# ::R8::
# 2026- EDG rtemis.org

# Times calls whose arguments take words of R8 (rule r8-words-in-r8-calls), where
# no other function has their names, in two release builds of R8 that alternate,
# each in its own process, the base twice. Prints the median microseconds of each
# call, the change from the base, and the base's from itself, in percent.
#
# Rscript bench/words.R <base library> <candidate library> [rounds]
args <- commandArgs(TRUE)

if (args[[1L]] == "time") {
  suppressPackageStartupMessages(library(R8, lib.loc = args[[2L]]))
  options(r8.namespace = "words")
  x <- Raven(id = 1:3, dose = c(2.5, 1, 4), g = c("a", "b", "a"))
  s <- new_struct("Dose", fields = list(mg = type_double()))(mg = 1)
  writeLines(c("a", "1"), csv <- tempfile(fileext = ".csv"))
  csv_type <- type_table(columns = list(a = type_double()))
  calls <- expression(
    type_table = type_table(columns = list(a = type_double())),
    new_struct = new_struct("S", fields = list(a = field(type_double()))),
    generic = generic("g", params(x, a = arg(type_double())), rules = list()),
    new_function = new_function("f", function(a = arg(type_double())) a),
    r8filter = r8filter(x, rule(dose > 1)),
    read_rows = x[1:3, ],
    read_rule = x[rule(dose > 1), ],
    write_rule = {
      y <- x
      y[rule(dose > 1), "dose"] <- 1
    },
    r8set = r8set(x, list(y = calc(dose * 2))),
    r8set_values = r8set(x, list(y = 1:3)),
    r8summarize = r8summarize(x, list(m = calc(mean(dose))), by = "g"),
    r8select = r8select(x, c("id", "g")),
    r8select_each = r8select(x, each(c("id", "g"))),
    r8drop = r8drop(x, "g"),
    r8unpivot = r8unpivot(x, "dose"),
    r8pivot = r8pivot(x, "g", values_from = "dose", by = "id"),
    r8map = r8map(x, calc(mean(each("dose")))),
    r8to_raven = r8to_raven(x),
    r8set_types = r8set_types(x, types = list(id = type_double())),
    r8read_table = r8read_table(csv, type = csv_type, verbosity = 0L),
    r8validate = r8validate(s),
    r8validate_rules = r8validate(x, rules = list(rule(dose > 0))),
    r8check = r8check(x, rules = list(rule(dose > 0)))
  )
  for (name in names(calls)) {
    f <- eval(bquote(function(n) {
      for (i in seq_len(n)) {
        .(calls[[name]])
      }
    }))
    f <- compiler::cmpfun(f)
    took <- function(n) {
      start <- Sys.time()
      f(n)
      as.numeric(Sys.time() - start, units = "secs")
    }
    n <- ceiling(0.3 / took(100L))
    each_call <- stats::median(vapply(1:15, function(k) took(n), 0)) / n * 1e6
    cat(name, each_call, "\n")
  }
  quit()
}

script <- sub("--file=", "", grep("^--file=", commandArgs(), value = TRUE))
rounds <- if (length(args) > 2L) as.integer(args[[3L]]) else 7L
once <- function(library) {
  run <- c("--vanilla", script, "time", library)
  out <- read.table(text = system2("Rscript", run, stdout = TRUE))
  stats::setNames(out[[2L]], out[[1L]])
}
runs <- replicate(rounds, sapply(args[c(1L, 2L, 1L)], once))
mid <- apply(runs, 1:2, stats::median)
base <- (mid[, 1L] + mid[, 3L]) / 2
change <- 100 * (mid[, 2L] / base - 1)
itself <- 100 * (mid[, 3L] / mid[, 1L] - 1)
print(round(cbind(base, candidate = mid[, 2L], change, itself), 2L))
