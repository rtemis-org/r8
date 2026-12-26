#!/bin/sh
# owned-values.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Times the values of a struct that the core owns, and counts their memory and
# the stack that the deepest one needs (bench/owned-values/src/main.rs). Builds
# the program in release against this checkout's crate, in CARGO_TARGET_DIR or
# target/, prints the machine, and runs it. Run from the repository root, under
# `caffeinate -i` on macOS:
#   sh bench/owned-values.sh
# with COUNTS ("1 1000 1000000"), the numbers of values, and RUNS (9) in the
# environment.

set -eu

target=${CARGO_TARGET_DIR:-$PWD/target/bench-owned-values}
cp -p rust/Cargo.lock bench/owned-values/
cargo build --quiet --release --jobs "${JOBS:-4}" \
  --manifest-path bench/owned-values/Cargo.toml --target-dir "$target"
echo "# $(sysctl -n machdep.cpu.brand_string 2>/dev/null || uname -m), $(git rev-parse --short HEAD), $(date -u +%Y-%m-%dT%H:%M:%SZ)"
"$target/release/r8-bench-owned-values" run "${RUNS:-9}" ${COUNTS:-1 1000 1000000}
"$target/release/r8-bench-owned-values" stacks
