#!/bin/sh
# owned-chain.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Times a chain of operations over the table that the core owns, from .r8d files
# to a .r8d file, and prints its median milliseconds, its peak of allocated bytes,
# and the hash of its result, on one thread and on R8's default. The library holds
# a release build of R8. Run from the repository root, under `caffeinate -i` on
# macOS:
#   sh bench/owned-chain.sh <library>
# with ROWS (1000000) and ROUNDS (10) in the environment.

set -eu

export R_LIBS="$1"
target=${CARGO_TARGET_DIR:-$PWD/target/bench-owned-tables}
cp -p rust/Cargo.lock bench/owned-tables/
cargo build --quiet --release --jobs 4 --bin chain \
  --manifest-path bench/owned-tables/Cargo.toml --target-dir "$target"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
Rscript --vanilla bench/owned-chain.R "$work" "${ROWS:-1000000}"
echo "# $(sysctl -n machdep.cpu.brand_string 2>/dev/null || uname -m), $(git rev-parse --short HEAD), $(date -u +%Y-%m-%dT%H:%M:%SZ)"
printf 'threads\tms\tpeak_bytes\thash\n'
for threads in 1 "$(Rscript --vanilla -e 'cat(R8:::r8_builtin_threads())')"; do
  "$target/release/chain" "$work" "${ROUNDS:-10}" "$threads"
done
