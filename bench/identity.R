# identity.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Times the work that reads the identity of declarations and rules: the
# registration of 1,000 independent struct types with rules; the registration of
# 1,000 such types in a chain, each holding the one before it, so that each
# declaration hash covers every type before it; a second declaration of the flat
# types, which compares each with its registered declaration; and a raven of 500
# own rules, built with its rules (the check of duplicate rules), bound to an
# equal raven (the comparison of rules), compared with it, and hashed; and bound
# to and compared with a raven whose rules differ from its own only in the kind
# of their bounds, doubles for integers, which are other rules: the bind is
# refused (`bind_rules`), and the time includes the refusal's message. Then the
# construction of a value of a flat type, its value hash, and the value hash of
# a value nested 10 deep, in a chain of types of its own. Each call on a raven
# is timed as the median over reps of 50 calls, and each construction and value
# hash as the median over reps of 10,000 calls. Runs against the installed R8:
# Rscript bench/identity.R [reps].
# spec: R8/cleanup#the-baseline-of-identity

suppressPackageStartupMessages(library(R8))

args <- commandArgs(trailingOnly = TRUE)
reps <- if (length(args)) as.integer(args[[1]]) else 5L
n_types <- 1000L
n_rules <- 500L

elapsed <- function(expr) {
  t0 <- proc.time()[["elapsed"]]
  force(expr)
  proc.time()[["elapsed"]] - t0
}

type_rules <- function(i) {
  list(
    eval(bquote(rule(a < .(i + 10L), id = "A_MAX"))),
    eval(bquote(rule(b >= .(-as.double(i)), id = "B_MIN"))),
    eval(bquote(rule(a + b < .(2 * i + 0.5), id = "SUM"))),
    rule(nchar(c) > 0L, id = "C_SET")
  )
}

flat_fields <- list(a = type_integer(), b = type_double(), c = type_character())

declare_flat <- function(prefix) {
  for (i in seq_len(n_types)) {
    new_struct(paste0(prefix, i), fields = flat_fields, rules = type_rules(i))
  }
}

rows <- list()
add <- function(measure, n, seconds) {
  rows[[length(rows) + 1L]] <<- data.frame(
    measure = measure,
    n = n,
    ms = round(1e3 * seconds, 3),
    us_each = round(1e6 * seconds / n, 2)
  )
}

add("register flat types", n_types, elapsed(declare_flat("Flat")))
add("declare flat types again", n_types, elapsed(declare_flat("Flat")))

block <- 250L
prev <- new_struct("Chain0", fields = flat_fields, rules = type_rules(0L))
for (start in seq(1L, n_types, by = block)) {
  ids <- start:(start + block - 1L)
  s <- elapsed(
    for (i in ids) {
      prev <- new_struct(
        paste0("Chain", i),
        fields = c(list(prev = prev), flat_fields),
        rules = type_rules(i)
      )
    }
  )
  add(
    sprintf("register chain types %d-%d", start, start + block - 1L),
    block,
    s
  )
}

make_rules <- function(bound = function(i) i + 1000L) {
  lapply(seq_len(n_rules), function(i) {
    eval(bquote(rule(a < .(bound(i)), id = .(sprintf("R%03d", i)))))
  })
}
raven_rules <- make_rules()
df <- data.frame(a = seq_len(1000L), b = as.double(seq_len(1000L)))

median_of <- function(f, inner = 50L) {
  median(vapply(
    seq_len(reps),
    function(k) {
      elapsed(
        for (j in seq_len(inner)) {
          f()
        }
      )
    },
    numeric(1)
  )) /
    inner
}

x <- r8to_raven(df, rules = raven_rules)
y <- r8to_raven(df, rules = make_rules())
add(
  "raven with 500 rules: r8to_raven()",
  n_rules,
  median_of(function() r8to_raven(df, rules = raven_rules))
)
z <- r8to_raven(df, rules = make_rules(function(i) i + 1000))
add(
  "raven with 500 rules: rbind(x, y)",
  n_rules,
  median_of(function() rbind(x, y))
)
add(
  "raven with 500 rules: rbind(x, z), double bounds",
  n_rules,
  median_of(function() {
    tryCatch(rbind(x, z), r8_error_bind_rules = function(e) NULL)
  })
)
add(
  "raven with 500 rules: r8equal(x, y)",
  n_rules,
  median_of(function() r8equal(x, y))
)
add(
  "raven with 500 rules: r8equal(x, z), double bounds",
  n_rules,
  median_of(function() r8equal(x, z))
)
add("raven with 500 rules: r8hash(x)", n_rules, median_of(function() r8hash(x)))

n_values <- 10000L
Flat1 <- new_struct("Flat1", fields = flat_fields, rules = type_rules(1L))
v <- Flat1(a = 0L, b = 0, c = "x")
deep <- new_struct("Deep0", fields = flat_fields, rules = type_rules(0L))
v_deep <- deep(a = 0L, b = 0, c = "x")
for (i in seq_len(10L)) {
  deep <- new_struct(
    paste0("Deep", i),
    fields = c(list(prev = deep), flat_fields),
    rules = type_rules(i)
  )
  v_deep <- deep(prev = v_deep, a = 0L, b = 0, c = "x")
}
add(
  "construct a value of a flat type",
  1L,
  median_of(function() Flat1(a = 0L, b = 0, c = "x"), n_values)
)
add(
  "r8hash() of a value of a flat type",
  1L,
  median_of(function() r8hash(v), n_values)
)
add(
  "r8hash() of a value nested 10 deep",
  1L,
  median_of(function() r8hash(v_deep), n_values)
)

out <- do.call(rbind, rows)
cat(sprintf(
  "R8 %s, built %s; load average %s\n\n",
  packageVersion("R8"),
  packageDescription("R8")$Built,
  paste(system("sysctl -n vm.loadavg", intern = TRUE), collapse = " ")
))
print(out, row.names = FALSE)
