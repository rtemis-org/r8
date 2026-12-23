#!/bin/sh
# encode.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Measures the documents of derived types at each commit given (HEAD by
# default): builds bench/encode against the crates of each commit, in
# release with `lto = true` and `codegen-units = 1`, the profile of R's and
# Python's bindings, which bench/encode/Cargo.toml sets and this script copies
# into each commit's tree, under target/bench-encode; prints each build's
# allocations once (bin `alloc`), then times the builds in turn, `rounds`
# times (bin `r8-bench-encode`, `runs` runs a case and operation). Run from the
# repository root, under `caffeinate -i` on macOS:
#   sh bench/encode.sh [commit ...]
# with RUNS (9) and ROUNDS (2) in the environment.
# spec: R8/cleanup#the-cost-program-of-fieldvalue

set -eu

runs=${RUNS:-9}
rounds=${ROUNDS:-2}
[ $# -gt 0 ] || set -- HEAD
work=$PWD/target/bench-encode
mkdir -p "$work"
echo "machine: $(sysctl -n machdep.cpu.brand_string 2>/dev/null || uname -m), $(date -u +%Y-%m-%dT%H:%M:%SZ)"

shas=""
for c in "$@"; do
  sha=$(git rev-parse --short "$c")
  src=$work/src-$sha
  # A commit's tree never changes: an earlier extraction is kept, and cargo
  # builds again only what changed since.
  if [ ! -d "$src/rust" ]; then
    mkdir -p "$src"
    git archive "$sha" rust | tar -x -C "$src"
  fi
  mkdir -p "$src/bench/encode"
  cp -pR bench/encode/Cargo.toml bench/encode/src "$src/bench/encode/"
  cp -p "$src/rust/Cargo.lock" "$src/bench/encode/"
  cargo build --quiet --release --bins --manifest-path "$src/bench/encode/Cargo.toml" \
    --target-dir "$work/build"
  cp "$work/build/release/r8-bench-encode" "$work/time-$sha"
  cp "$work/build/release/alloc" "$work/alloc-$sha"
  shas="$shas $sha"
done

for sha in $shas; do
  echo "== $sha, allocations: case operation allocations bytes peak_bytes"
  "$work/alloc-$sha"
done
r=1
while [ $r -le "$rounds" ]; do
  for sha in $shas; do
    echo "== $sha, round $r of $rounds, $runs runs: case operation least_ms median_ms repeats"
    "$work/time-$sha" "$runs"
  done
  r=$((r + 1))
done
