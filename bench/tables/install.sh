#!/bin/sh
# install.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Installs the release build of R8 from this checkout into a library, then
# r8benchR (bench/r8bench/), whose `spread()` the maps call with its body in
# Rust, built against the same crates, with its tracked Cargo.lock restored after
# the build; and writes <library>/r8-build.json, of
# R8's build: the commit, the number of paths under r/
# and rust/ with uncommitted changes, the seconds of `R CMD INSTALL`,
# whether its Cargo target directory started empty, and the size of the
# shared object. The build is the CRAN build
# (NOT_CRAN unset, the vendored crates, two jobs) against this checkout's
# crates (R8_CRATES_PATH), without the oracle and, but for "counted", without
# the counting allocator.
# With "cold", Cargo builds into a new, empty target directory, which the
# script removes, so the seconds include every dependency; otherwise it
# reuses R8_TARGET_DIR, by default target/r. With "unchecked" as the third
# argument, R8 is built with the feature `unchecked` (R8_UNCHECKED), whose checks
# of values report no problem, into its own target directory, so that a
# comparison with the checked build gives the time of the checks. With "counted",
# R8 is built with the feature `alloc-stats` (R8_ALLOC_STATS), whose allocator
# counts the allocations of a call for the pass `allocations` of worker.R, into
# its own target directory. Run from the repository root:
# sh bench/tables/install.sh <library> [warm|cold] [checked|unchecked|counted].

set -eu

lib=$1
mode=${2:-warm}
checks=${3:-checked}
unchecked=
counted=
case "$checks" in
  checked) ;;
  unchecked) unchecked=1 ;;
  counted) counted=1 ;;
  *)
    echo "The third argument is checked, unchecked, or counted, not $checks" >&2
    exit 1
    ;;
esac
mkdir -p "$lib"
lib=$(cd "$lib" && pwd)
root=$PWD
work=$(mktemp -d)
if [ "$mode" = cold ]; then
  target="$work/target"
  mkdir -p "$target"
else
  target=${R8_TARGET_DIR:-$root/target/r}
  if [ "$checks" != checked ]; then
    target="$target-$checks"
  fi
fi

(cd "$work" && R CMD build --no-build-vignettes --no-manual "$root/r" > build.log 2>&1)
start=$(date +%s)
env -u NOT_CRAN -u DEBUG \
  R8_ORACLE= R8_UNCHECKED="$unchecked" R8_ALLOC_STATS="$counted" R8_CRATES_PATH="$root/rust/crates" R8_TARGET_DIR="$target" \
  R CMD INSTALL --library="$lib" "$work"/R8_*.tar.gz > "$work/install.log" 2>&1 || {
  tail -40 "$work/install.log" >&2
  rm -rf "$work"
  exit 1
}
seconds=$(($(date +%s) - start))
env -u NOT_CRAN -u DEBUG -u R8_ALLOC_STATS R_LIBS="$lib" R8_TARGET_DIR="$target" \
  sh "$root/r/tools/cargo-locked.sh" "$root/bench/r8bench/r8benchR/src/rust" \
  R CMD INSTALL --no-test-load --library="$lib" "$root/bench/r8bench/r8benchR" > "$work/install-r8benchR.log" 2>&1 || {
  tail -40 "$work/install-r8benchR.log" >&2
  rm -rf "$work"
  exit 1
}
so=$(ls "$lib"/R8/libs/R8.so "$lib"/R8/libs/R8.dll 2>/dev/null | head -n 1)
bytes=$(wc -c < "$so" | tr -d ' ')
commit=$(git rev-parse --short HEAD)
changes=$(git status --porcelain -- r rust | wc -l | tr -d ' ')
rustc=$(rustc --version | sed 's/^rustc \([^ ]*\).*$/\1/')
cat > "$lib/r8-build.json" <<EOF
{
  "commit": "$commit",
  "uncommitted_build_paths": $changes,
  "date": "$(date +%Y-%m-%dT%H:%M:%S%z)",
  "install_seconds": $seconds,
  "target": "$mode",
  "checks": "$checks",
  "shared_object_bytes": $bytes,
  "rustc": "$rustc"
}
EOF
rm -rf "$work"
echo "Installed R8 and r8benchR ($commit, $changes uncommitted paths under r/ and rust/) into $lib in $seconds s ($mode); $bytes B shared object."
