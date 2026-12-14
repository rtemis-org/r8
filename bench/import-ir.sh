#!/bin/sh
# import-ir.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Times the import of IR documents, IrDocument::from_json(), over the IR
# documents of this checkout's conformance corpus, at each commit given (HEAD
# by default): builds bench/import-ir against the crate of each commit, in
# release, under target/bench-import; keeps the documents that every build
# reads; and runs the builds in turn, `rounds` times, each run printing the
# tiers of bench/import-ir/src/main.rs. Run from the repository root:
#   sh bench/import-ir.sh [commit ...]
# with PASSES (200), RUNS (9), and ROUNDS (2) in the environment.
# spec: R8/cleanup#the-import-of-ir-documents

set -eu

passes=${PASSES:-200}
runs=${RUNS:-9}
rounds=${ROUNDS:-2}
[ $# -gt 0 ] || set -- HEAD
root=$PWD
work=$root/target/bench-import
mkdir -p "$work"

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
  mkdir -p "$src/bench/import-ir"
  cp -pR bench/import-ir/Cargo.toml bench/import-ir/src "$src/bench/import-ir/"
  cp -p "$src/rust/Cargo.lock" "$src/bench/import-ir/"
  cargo build --quiet --release --manifest-path "$src/bench/import-ir/Cargo.toml" \
    --target-dir "$work/build"
  cp "$work/build/release/r8-bench-import-ir" "$work/bin-$sha"
  "$work/bin-$sha" list conformance | sort > "$work/keys-$sha"
  shas="$shas $sha"
done

# The documents that every build reads.
first=1
for sha in $shas; do
  if [ $first = 1 ]; then cp "$work/keys-$sha" "$work/keys"; first=0; continue; fi
  comm -12 "$work/keys" "$work/keys-$sha" > "$work/keys.next"
  mv "$work/keys.next" "$work/keys"
done
for sha in $shas; do
  echo "$sha reads $(wc -l < "$work/keys-$sha") documents"
done
echo "every build reads $(wc -l < "$work/keys") documents"

r=1
while [ $r -le "$rounds" ]; do
  for sha in $shas; do
    echo "== $sha, round $r of $rounds, $runs runs of $passes passes"
    "$work/bin-$sha" time conformance "$work/keys" "$passes" "$runs"
  done
  r=$((r + 1))
done
