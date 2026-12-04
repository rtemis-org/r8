#!/bin/sh
# bench.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Runs the benchmark of files on a release build of the tree: installs R8
# (bench/tables/install.sh) and R8.io into a temporary library, runs run.R
# against it, prints the tables of report.R, and removes the library. On a
# committed tree it writes bench/results/<commit>.files.jsonl and
# <commit>.files.meta.json. On a tree with uncommitted changes it requires
# `label=<label>` and `out=<directory>` outside bench/results, and writes
# <directory>/<label>.files.jsonl and <label>.files.meta.json, as it does on
# any tree given `out=` (and `label=`). The argument `quick` runs the tier
# `quick` and adds `-quick` to the stem. With `library=<path>`, it runs against
# that library, which holds R8 and R8.io, and installs nothing. Every other
# `key=value` argument passes to run.R. `just bench-files` runs this from the
# repository root.
# spec: R8/r8d#benchmark

set -eu

label=""
out=""
library=""
rest=""
tier=""
for a in "$@"; do
  case "$a" in
    quick) tier="-quick"; rest="$rest quick" ;;
    label=*) label=${a#label=} ;;
    out=*) out=${a#out=} ;;
    library=*) library=${a#library=} ;;
    *) rest="$rest $a" ;;
  esac
done

sha=$(git rev-parse --short HEAD)
clean=$([ -z "$(git status --porcelain)" ] && echo yes || echo no)
if [ -z "$out" ] && [ "$clean" = yes ]; then
  label=${label:-$sha}
  stem="bench/results/$label$tier"
else
  if [ -z "$label" ] || [ -z "$out" ]; then
    echo "The tree has uncommitted changes; give label=<label> and out=<directory>." >&2
    exit 1
  fi
  mkdir -p "$out"
  out=$(cd "$out" && pwd)
  case "$out" in
    "$PWD"/bench/results*)
      if [ "$clean" = no ]; then
        echo "The results of a tree with uncommitted changes go outside bench/results." >&2
        exit 1
      fi
      ;;
  esac
  stem="$out/$label$tier"
fi

work=""
if [ -z "$library" ]; then
  work=$(mktemp -d)
  library="$work/library"
  sh bench/tables/install.sh "$library"
  # R8.io's release build against this checkout's crates, in its own target
  # directory.
  (cd "$work" && R CMD build --no-build-vignettes --no-manual "$OLDPWD/r-io" > build-io.log 2>&1)
  env -u NOT_CRAN -u DEBUG \
    R8_CRATES_PATH="$PWD/rust/crates" R8_TARGET_DIR="${R8_IO_TARGET_DIR:-$PWD/target/r-io}" \
    R_LIBS="$library" R CMD INSTALL --library="$library" "$work"/R8.io_*.tar.gz > "$work/install-io.log" 2>&1 || {
    tail -40 "$work/install-io.log" >&2
    rm -rf "$work"
    exit 1
  }
fi
# shellcheck disable=SC2086
Rscript --vanilla bench/files/run.R library="$library" out="$stem" label="$label" $rest
Rscript --vanilla bench/files/report.R "$stem"
if [ -n "$work" ]; then
  rm -rf "$work"
fi
