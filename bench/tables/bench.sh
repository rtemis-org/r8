#!/bin/sh
# bench.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Runs the benchmark of table operations on a release build of the tree:
# installs R8 into a temporary library (install.sh), runs run.R against it,
# adds the scenarios' code to the provenance (code.R), prints the tables of
# report.R, and removes the library. On a committed tree it writes
# bench/results/<commit>.tables.jsonl and <commit>.tables.meta.json. On a
# tree with uncommitted changes it requires `label=<label>` and
# `out=<directory>` outside bench/results, and writes
# <directory>/<label>.tables.jsonl and <label>.tables.meta.json, as it does on
# any tree given `out=` (and `label=`). The argument
# `quick` runs the tier `quick` (matrix.R) and adds `-quick` to the stem, and
# `peers` the tier `peers`, adding `-peers`. With
# `library=<path>`, it runs against that library and installs nothing. Every
# other `key=value` argument passes to run.R. `just bench-tables` runs this
# from the repository root.
# spec: R8/raven#table-benchmarks

set -eu

label=""
out=""
library=""
rest=""
tier=""
for a in "$@"; do
  case "$a" in
    quick) tier="-quick"; rest="$rest quick" ;;
    peers) tier="-peers"; rest="$rest peers" ;;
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
fi
# shellcheck disable=SC2086
Rscript --vanilla bench/tables/run.R library="$library" out="$stem" label="$label" $rest
R_LIBS="$library" Rscript --vanilla bench/tables/code.R "$stem"
Rscript --vanilla bench/tables/report.R "$stem"
if [ -n "$work" ]; then
  rm -rf "$work"
fi
