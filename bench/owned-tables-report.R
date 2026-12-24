# owned-tables-report.R
# ::r8 bench::
# 2026- EDG rtemis.org

# Prints a line for each operation of bench/owned-tables.sh: the columns of the
# table, whether cells are missing, the operation, the median milliseconds of
# R8 in R, the core, and polars, and the work that one system does and another
# skips. Arguments: the directory of `r.tsv` and `core.tsv`, the columns, and
# whether cells are missing.

args <- commandArgs(trailingOnly = TRUE)
read <- function(file, ids) {
  x <- strsplit(readLines(file.path(args[[1L]], file)), "\t", fixed = TRUE)
  of <- vapply(x, function(l) paste(l[ids], collapse = " "), "")
  stats::setNames(vapply(x, function(l) stats::median(as.numeric(l[-ids])), 0), of)
}
r <- read("r.tsv", 1L)
rust <- read("core.tsv", 1:2)

EXTRACT <- "R8 carries the facts and the rules of the table"
CHECKED <- "R and the core check the types and the rules; polars checks neither"
WORK <- c(
  filter_rule = EXTRACT,
  filter_index = EXTRACT,
  select_columns = EXTRACT,
  sort = EXTRACT,
  bind = "R8 checks that the types, the facts, and the rules agree; polars copies the cells into one chunk, which its own concat leaves out by default",
  calc_element = "R8 infers and checks the type of the column",
  calc_grouped = "R8 sums exactly, and infers and checks the type of the column",
  summarize_grouped = "R8 sums exactly and sorts the groups; polars sums doubles by thread and leaves the groups in no order",
  write_column = CHECKED,
  write_column_rule = CHECKED,
  write_cells = CHECKED,
  rename = CHECKED,
  filter_text = EXTRACT,
  read_file = "R checks the table that it reads; the core's program makes a raven and converts it, which checks it twice; polars reads no .r8d file"
)
# The longest name that starts an operation's: `write_column_rule`, not `write_column`.
work_of <- function(id) {
  named <- names(WORK)[startsWith(id, names(WORK))]
  WORK[[named[[which.max(nchar(named))]]]]
}
work <- vapply(names(r), work_of, "")
cat(
  sprintf(
    "%s\t%s\t%s\t%.4f\t%.4f\t%.4f\t%s\n",
    args[[2L]], args[[3L]], names(r), r,
    rust[paste(names(r), "core")], rust[paste(names(r), "polars")], work
  ),
  sep = ""
)
