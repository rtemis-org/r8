#!/bin/sh
# text-layouts.sh
# ::r8 bench::
# 2026- EDG rtemis.org

# Times three layouts of a column of texts under the core's table operations
# (bench/text-layouts/src/main.rs): offsets and bytes, views of 16 bytes, and
# codes into one pool of the distinct texts. Builds the program in release
# against this checkout's crate, in CARGO_TARGET_DIR or target/, prints the
# machine, and runs it. Run from the repository root, under `caffeinate -i` on
# macOS:
#   sh bench/text-layouts.sh
# with ROWS (1000000), RUNS (9), MS (400), the milliseconds of the runs of one
# measurement, and CASES (all), the numbers of the cases from 0 (7 to 12 are those
# of bench/text-layouts/src/second.rs, 13 that of
# bench/text-layouts/src/unpivot.rs, and 14 that of
# bench/text-layouts/src/slice.rs), in the environment.

set -eu

target=${CARGO_TARGET_DIR:-$PWD/target/bench-text-layouts}
cp -p rust/Cargo.lock bench/text-layouts/
cargo build --quiet --release --jobs 4 --manifest-path bench/text-layouts/Cargo.toml \
  --target-dir "$target"
echo "# $(sysctl -n machdep.cpu.brand_string 2>/dev/null || uname -m), $(git rev-parse --short HEAD), $(date -u +%Y-%m-%dT%H:%M:%SZ)"
"$target/release/r8-bench-text-layouts" "${ROWS:-1000000}" "${RUNS:-9}" "${MS:-400}" \
  ${CASES:-}
