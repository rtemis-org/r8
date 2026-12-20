# descriptions.R
# ::R8::
# 2026- EDG rtemis.org

# %% TABLE_DESCRIPTIONS ----
# The descriptions of the parameters that R8's table operations share, which
# the declaration of each reads (`arg(description = )`): by parameter, and the
# descriptions of `verbosity` by the messages of the operation.
TABLE_DESCRIPTIONS <- list(
  table = "An R8 table.",
  n_threads = paste(
    "The threads that the work in Rust may use; `NULL` takes the setting",
    "`n_threads` (`r8setting()`), the option `r8.n_threads` or the",
    "built-in count."
  ),
  verbosity_rules = "0 writes no message; 1 the rules that the result leaves.",
  verbosity_filter = "0 writes no message; 1 the aggregates of the rule whose value is missing.",
  verbosity_join = "0 writes no message; 1 the keys taken by default, the rules that the result keeps and leaves, and the column types that it changes.",
  by_y = "The key columns of `y`, by name, in the order of `by`; `NULL` takes the names of `by`.",
  how = "The kind of join.",
  relationship = "How many rows of the other table each row may match.",
  must_match = "The tables whose every row matches a row of the other.",
  suffix_y = "The suffix of the names of the columns of `y` outside its keys whose names `x` holds; `NULL` adds none."
)
