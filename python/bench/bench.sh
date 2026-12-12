#!/bin/sh
# bench.sh
# ::rtemis.r8 bench::
# 2026- EDG rtemis.org

# Runs the benchmark of a value in Python on the crates of a commit: exports
# them, builds the prototype of `proto/` over them in release, installs it
# beside pydantic, msgspec, and attrs, and runs run.py with the arguments
# given. The working tree's crates are not read. `just bench` in python/ runs
# this; `just bench cases` prints what each system accepts.
# spec: R8/python#milestones

set -eu

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
work="$root/target/python-bench"
sha=$(git -C "$root" rev-parse --short "${R8_BENCH_COMMIT:-HEAD}")
RUSTUP_TOOLCHAIN=$(sed -n 's/^channel = "\(.*\)"$/\1/p' "$root/rust/rust-toolchain.toml")
export RUSTUP_TOOLCHAIN CARGO_TARGET_DIR="$work/target"

rm -rf "$work/src" "$work/wheels"
mkdir -p "$work/src/python/bench"
# `-m` dates the files at the export: cargo compares dates, and a file dated at its commit
# would pass for the one that the last build read.
git -C "$root" archive "$sha" rust | tar -xm -C "$work/src"
cp -R "$here/proto" "$work/src/python/bench/"
cd "$root/python"
uv run --no-sync maturin build --quiet --release --locked \
  --manifest-path "$work/src/python/bench/proto/Cargo.toml" --out "$work/wheels"
uv pip install --quiet --reinstall "$work"/wheels/*.whl
cd "$here"
if [ "${1:-}" = cases ]; then
  exec uv run --no-sync python cases.py
fi
exec uv run --no-sync python run.py "$sha" "$@"
