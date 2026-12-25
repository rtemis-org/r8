#!/bin/sh
# hosts.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Times a call from one process to another, whose worker is a process of R, of
# Python, or of the core alone (bench/hosts/): the start of the worker; an empty
# call over pipes and over a pair of sockets; and a table of doubles there, and
# there and back, by each way of bench/hosts/src/main.rs. A table on the disk is
# read back at once, so the system holds it in its cache, and no read waits for
# the drive. R8 in R reads and writes files alone. It prints lines of a case, a
# measure, and its median. The library holds a release build of R8, and the
# Python one of rtemis.r8, both of this checkout. Run from the repository root:
#   sh bench/hosts.sh <library> <python>
# with PARTS ("start empty small sizes large"), WORKERS of the tables ("core R
# Python"), STARTS (20), CALLS (10000), and ROUNDS (7, of the large table) in the
# environment.

set -eu

export R_LIBS="$1"
python=$2
target=${CARGO_TARGET_DIR:-$PWD/target/bench-hosts}
here=$PWD/bench/hosts
cp -p rust/Cargo.lock bench/hosts/
cargo build --quiet --release --jobs 4 --manifest-path bench/hosts/Cargo.toml --target-dir "$target"
hosts=$target/release/r8-bench-hosts
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/tmp" "$work/empty"
cp "$here/worker.c" "$work/"
(cd "$work" && R CMD SHLIB worker.c > /dev/null 2>&1)
Rscript --vanilla -e 'suppressPackageStartupMessages(library(R8))' -e 'a <- commandArgs(TRUE)' -e '
  for (d in list(c(1000, 10), c(10000, 13), c(10000, 50), c(10000, 200), c(10000, 800),
                 c(10000, 3000))) {
    set.seed(1)
    x <- as.data.frame(matrix(rnorm(prod(d)), d[1L]))
    file <- file.path(a, paste0(d[2L], ".r8d"))
    r8write(r8to_raven(x, verbosity = 0), file, verbosity = 0)
  }' "$work"

# The workers start in an empty directory, without a profile of the user.
export TMPDIR="$work/tmp"
cd "$work/empty"
r_worker="R --no-echo --no-init-file --no-environ --no-restore --no-save --file=$here/worker.R --args $work/worker.so"
py_worker="$python -I $here/worker.py"
echo "# $(sysctl -n machdep.cpu.brand_string 2>/dev/null || uname -m), $(git -C "$here" rev-parse --short HEAD), $(date -u +%Y-%m-%dT%H:%M:%SZ)"

# A measurement of a table, where its label names one of the workers asked for.
table() {
  case " ${WORKERS:-core R Python} " in *" ${1%% *} "*) "$hosts" table "$@" ;; esac
}

for part in ${PARTS:-start empty small sizes large}; do
  case $part in
  start)
    for loaded in bare R8; do "$hosts" start "R $loaded" "${STARTS:-20}" $r_worker $loaded; done
    for loaded in bare r8; do "$hosts" start "Python $loaded" "${STARTS:-20}" $py_worker $loaded; done
    "$hosts" start core "${STARTS:-20}" "$hosts"
    ;;
  empty)
    for over in pipe socket; do
      "$hosts" empty "R $over" "${CALLS:-10000}" $over $r_worker R8
      "$hosts" empty "Python $over" "${CALLS:-10000}" $over $py_worker r8
      "$hosts" empty "core $over" "${CALLS:-10000}" $over "$hosts"
    done
    ;;
  # Tables of 10,000 rows that take about 1, 4, 16, and 64 MB.
  sizes)
    for columns in 13 50 200 800; do
      for way in pipe stream file; do
        table "core $columns columns $way there" 30 $way there "$work/$columns.r8d" "$hosts"
      done
    done
    ;;
  *)
    if [ "$part" = small ]; then file=10 rounds=200; else file=3000 rounds=${ROUNDS:-7}; fi
    file=$work/$file.r8d
    for back in there back; do
      for way in pipe stream file kept-file mapped-file mapped-memory; do
        table "core $part $way $back" $rounds $way $back "$file" "$hosts"
      done
      table "R $part file $back" $rounds file $back "$file" $r_worker R8
      for way in pipe file mapped-file; do
        table "Python $part $way $back" $rounds $way $back "$file" $py_worker r8
      done
    done
    table "core $part in-place there" $rounds in-place there "$file" "$hosts"
    ;;
  esac
done
