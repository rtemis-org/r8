# The R half of test_hosts.py: declares the types that the Python half declares, reads
# the files that Python wrote, and writes its own.
#
# Rscript hosts.R <directory>

suppressPackageStartupMessages(library(R8))
options(r8.namespace = "hosts_test")
directory <- commandArgs(trailingOnly = TRUE)[[1L]]
path <- function(name) file.path(directory, name)
put <- function(name, text) {
  writeLines(enc2utf8(text), path(name), useBytes = TRUE)
}

GBM <- new_struct(
  "GBM",
  description = "A boosted model",
  fields = list(
    n_trees = field(type_integer(min = 1L), default = 100L),
    learning_rate = type_double(exclusive_min = 0),
    weights = type_vec(type_double(min = 0))
  ),
  rules = list(rule(learning_rate <= 0.5, id = "RATE"))
)

Visits <- new_table_type(
  "Visits",
  columns = list(
    patient = column(type_character(), unique = TRUE),
    start = column(type_double(min = 0), unit = "days"),
    end = type_double(),
    `mean sbp` = column(type_integer(), required = FALSE)
  ),
  rules = list(rule(end >= start, id = "ORDER"))
)

Kernel <- new_enum(
  "Kernel",
  variants = list(
    Linear = variant(),
    Rbf = variant(fields = list(gamma = type_double(exclusive_min = 0))),
    Held = variant(of = GBM)
  )
)

Fit <- new_struct("Fit", fields = list(kernels = type_vec(Kernel)))

Study <- new_struct(
  "Study",
  fields = list(
    visits = Visits,
    earlier = optional(Visits),
    parts = type_vec(Visits)
  )
)

Patients <- new_table_type(
  "Patients",
  columns = list(
    arm = type_factor(c("placebo", "drug")),
    stage = type_factor(c("I", "II", "III"), ordered = TRUE)
  )
)

gbm <- GBM(n_trees = 500L, learning_rate = 0.1, weights = c(0.5, 1))
visits <- Visits(
  patient = c("a", "b"),
  start = c(0, 1.5),
  end = c(2, 4),
  `mean sbp` = c(120L, 130L)
)

held <- Kernel@Held(n_trees = 500L, learning_rate = 0.1, weights = c(0.5, 1))
fit <- Fit(kernels = list(Kernel@Linear, Kernel@Rbf(gamma = 0.5), held))

study <- Study(visits = visits, parts = list(visits, visits))

patients <- Patients(
  arm = factor(c("drug", "placebo"), levels = c("placebo", "drug")),
  stage = factor(c("III", "I"), levels = c("I", "II", "III"), ordered = TRUE)
)

messages <- character()
read <- function(file) {
  withCallingHandlers(
    r8read(path(file)),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
}
equal <- c(
  identical(r8hash(read("python_gbm.r8d")), r8hash(gbm)),
  identical(r8hash(read("python_visits.r8d")), r8hash(visits)),
  identical(r8hash(read("python_fit.r8d")), r8hash(fit)),
  identical(r8hash(read("python_study.r8d")), r8hash(study)),
  identical(r8hash(read("python_patients.r8d")), r8hash(patients))
)
put("equal.txt", as.character(equal))
put("messages.txt", messages)

r8write(gbm, path("r_gbm.r8d"), verbosity = 0L)
r8write(visits, path("r_visits.r8d"), verbosity = 0L)
r8write(fit, path("r_fit.r8d"), verbosity = 0L)
r8write(study, path("r_study.r8d"), verbosity = 0L)
r8write(patients, path("r_patients.r8d"), verbosity = 0L)
put(
  "hashes.txt",
  vapply(list(gbm, visits, fit, study, patients), r8hash, character(1L))
)

json <- function(type, name, x) {
  put(paste0("r_", name, ".json"), r8to_json(x))
  put(paste0("r_", name, ".schema"), r8to_json_schema(type))
  put(paste0("r_", name, ".ir"), r8to_json(type))
  text <- readLines(path(paste0("python_", name, ".json")), encoding = "UTF-8")
  identical(r8hash(r8from_json(type, text)), r8hash(x))
}
json_equal <- c(
  json(GBM, "gbm", gbm),
  json(Visits, "visits", visits),
  json(Fit, "fit", fit),
  json(Study, "study", study),
  json(Patients, "patients", patients)
)
put("json_equal.txt", as.character(json_equal))

refused <- tryCatch(
  GBM(n_trees = 0L, learning_rate = 0.1, weights = 1),
  error = conditionMessage
)
put("refused.txt", refused)
