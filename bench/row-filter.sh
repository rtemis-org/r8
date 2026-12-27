#!/bin/sh
# row-filter.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Times the compile and the call of a filter and of a rule over the rows of a
# table, and the check of `all()` over the items of a value
# (bench/row-filter/src/main.rs), at each tree given: a commit, or a commit
# and a patch applied to it, written `<commit>+<patch>` (HEAD by default).
# Builds bench/row-filter against the crate of each tree, in release, under
# target/bench-row-filter, and runs the builds in turn, `rounds` times. Run
# from the repository root:
#   sh bench/row-filter.sh [commit | commit+patch ...]
# with ROWS (5000), PASSES (200), RUNS (9), and ROUNDS (3) in the environment.

set -eu

rows=${ROWS:-5000}
passes=${PASSES:-200}
runs=${RUNS:-9}
rounds=${ROUNDS:-3}
[ $# -gt 0 ] || set -- HEAD
root=$PWD
work=$root/target/bench-row-filter
mkdir -p "$work"

labels=""
for tree in "$@"; do
  commit=${tree%%+*}
  patch=""
  [ "$commit" = "$tree" ] || patch=${tree#*+}
  sha=$(git rev-parse --short "$commit")
  label=$sha
  if [ -n "$patch" ]; then
    label=$sha-$(shasum -a 256 "$patch" | cut -c1-8)
  fi
  src=$work/src-$label
  # A tree never changes: an earlier extraction is kept, and cargo builds
  # again only what changed since.
  if [ ! -d "$src/rust" ]; then
    mkdir -p "$src"
    git archive "$sha" rust | tar -x -C "$src"
    if [ -n "$patch" ]; then
      # The extraction is a repository of its own, so that git applies the
      # patch's paths from its root.
      abs=$(cd "$(dirname "$patch")" && pwd)/$(basename "$patch")
      (cd "$src" && git init -q && git apply --include='rust/*' "$abs")
    fi
  fi
  mkdir -p "$src/bench/row-filter"
  cp -pR bench/row-filter/Cargo.toml bench/row-filter/src "$src/bench/row-filter/"
  cp -p "$src/rust/Cargo.lock" "$src/bench/row-filter/"
  cargo build --quiet --release --manifest-path "$src/bench/row-filter/Cargo.toml" \
    --target-dir "$work/build"
  cp "$work/build/release/r8-bench-row-filter" "$work/bin-$label"
  labels="$labels $label"
done

r=1
while [ $r -le "$rounds" ]; do
  for label in $labels; do
    echo "== $label, round $r of $rounds, $runs runs of $passes calls, $rows rows"
    "$work/bin-$label" time "$rows" "$passes" "$runs"
    "$work/bin-$label" quantifiers "$rows" "$passes" "$runs"
  done
  r=$((r + 1))
done
