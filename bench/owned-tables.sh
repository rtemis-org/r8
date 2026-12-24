#!/bin/sh
# owned-tables.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Times the table that the core owns beside R8 in R and polars on the same data
# and operations, those of bench/tables/data.R and scenarios.R. By default, a
# table has 1 column, of doubles; 2 columns, of doubles and texts; or 15, of
# every kind; and 5% of its cells or none are missing. For each,
# bench/owned-tables.R writes the inputs and the hash of each result, and times
# R; bench/owned-tables/src/main.rs checks its results against the hashes, and
# polars' values against its own, and times both; and
# bench/owned-tables-report.R prints the median milliseconds. The library holds
# a release build of R8 of this checkout. Run from the repository root, under
# `caffeinate -i` on macOS:
#   sh bench/owned-tables.sh <library>
# with ROWS (1000000), COLUMNS ("1 2 15"), ROUNDS (10), THREADS (R8's default
# in R), and TEXTS ("repeated", 10,000 texts, or "distinct", one for each row) in
# the environment.

set -eu

export R_LIBS="$1"
target=${CARGO_TARGET_DIR:-$PWD/target/bench-owned-tables}
cp -p rust/Cargo.lock bench/owned-tables/
cargo build --quiet --release --jobs 4 --manifest-path bench/owned-tables/Cargo.toml \
  --target-dir "$target"
threads=${THREADS:-$(Rscript --vanilla -e 'cat(R8:::r8_builtin_threads())')}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
echo "# $(sysctl -n machdep.cpu.brand_string 2>/dev/null || uname -m), $(git rev-parse --short HEAD), $threads threads, ${TEXTS:-repeated} texts, $(date -u +%Y-%m-%dT%H:%M:%SZ)"
printf 'columns\tmissing\toperation\tR\tcore\tpolars\twork\n'
for columns in ${COLUMNS:-1 2 15}; do
  for missing in 0 1; do
    Rscript --vanilla -e "options(r8.n_threads = ${threads}L)" \
      -e 'source("bench/owned-tables.R")' \
      "$work" "${ROWS:-1000000}" "$columns" "$missing" "${ROUNDS:-10}" \
      "${TEXTS:-repeated}" > "$work/r.tsv"
    POLARS_MAX_THREADS="$threads" "$target/release/r8-bench-owned-tables" "$work" "${ROUNDS:-10}" "$threads" > "$work/core.tsv"
    Rscript --vanilla bench/owned-tables-report.R "$work" "$columns" "$missing"
  done
done
