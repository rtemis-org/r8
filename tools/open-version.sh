#!/usr/bin/env bash
# Opens version X.Y.Z on devel: writes it to the workspace crates, the binding
# crate r8-r, the R package R8, and the Python package rtemis-r8 with its
# binding crate, sets every requirement between them to
# X.Y, the binding's requirements of rtemis-r8 and rtemis-r8-io to X.Y.Z, so
# that no build takes the release that its Cargo.lock names in place of the
# crates of R8_CRATES_PATH, and the pins of rtemis-r8-parser by rtemis-r8 and
# rtemis-r8-macros to =X.Y.Z, refreshes rust/Cargo.lock, python/Cargo.lock,
# python/uv.lock, and the locks of the test packages, whose crates are those of
# this checkout,
# and gives r/NEWS.md the version's heading: the heading of the development
# version at the top takes the version's name, and a NEWS.md without one gains
# the heading. The golden record of declarations carries its writer's version,
# which a reader of another minor version refuses, so its test writes it again.
# The binding's committed Cargo.lock and vendored crates keep the
# published rtemis-r8 and rtemis-r8-parser until `just update-crates` in r/.
# Run from the repository root.
set -euo pipefail

version=${1:?usage: tools/open-version.sh X.Y.Z}
if [[ ! "$version" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
  echo "The version is X.Y.Z: $version" >&2
  exit 1
fi
mm=$(echo "$version" | cut -d. -f1,2)

# sed -i takes an argument on macOS and none on Linux.
edit() { sed -i.bak "$1" "$2" && rm "$2.bak"; }

edit "1,/^version = /s/^version = \".*\"$/version = \"$version\"/" rust/Cargo.toml
edit "s/^\(rtemis-r8-parser = {.*version = \"\)[^\"]*\"/\1=$version\"/" rust/crates/rtemis-r8/Cargo.toml
edit "s/^\(rtemis-r8-parser = {.*version = \"\)[^\"]*\"/\1=$version\"/" rust/crates/rtemis-r8-macros/Cargo.toml
edit "s/^\(rtemis-r8-macros = {.*version = \"\)[^\"]*\"/\1$mm\"/" rust/crates/rtemis-r8/Cargo.toml
edit "s/^\(rtemis-r8 = {.*version = \"\)[^\"]*\"/\1$mm\"/" rust/crates/rtemis-r8-api/Cargo.toml
edit "s/^\(rtemis-r8-macros = {.*version = \"\)[^\"]*\"/\1$mm\"/" rust/crates/rtemis-r8-api/Cargo.toml
edit "s/^\(rtemis-r8 = {.*version = \"\)[^\"]*\"/\1$mm\"/" rust/crates/rtemis-r8-io/Cargo.toml
edit "1,/^version = /s/^version = '.*'$/version = '$version'/" r/src/rust/Cargo.toml
edit "s/^rtemis-r8 = '.*'$/rtemis-r8 = '$version'/" r/src/rust/Cargo.toml
edit "s/^\(rtemis-r8 = {.*version = '\)[^']*'/\1$version'/" r/src/rust/Cargo.toml
edit "s/^\(rtemis-r8-io = {.*version = '\)[^']*'/\1$version'/" r/src/rust/Cargo.toml
edit "s/^Version: .*/Version: $version/" r/DESCRIPTION
edit "1,/^version = /s/^version = \".*\"$/version = \"$version\"/" python/Cargo.toml
edit "1,/^version = /s/^version = \".*\"$/version = \"$version\"/" python/pyproject.toml
# The heading of r/NEWS.md: the development version at the top takes the
# version's name.
if ! grep -q "^# R8 $version\$" r/NEWS.md; then
  if head -n 1 r/NEWS.md | grep -qE '^# R8 ([0-9.]*[.]9000|\(development version\))$'; then
    edit "1s/^# .*/# R8 $version/" r/NEWS.md
  else
    printf '# R8 %s\n\n' "$version" | cat - r/NEWS.md > r/NEWS.md.new && mv r/NEWS.md.new r/NEWS.md
  fi
fi
for d in rust python r/tests/testthat/packages/*/src/rust; do
  (cd "$d" && cargo update --workspace --offline)
done
(cd python && uv lock --offline)
(cd rust && R8_UPDATE_RECORD=1 cargo test -q -p rtemis-r8-tests --test record \
  the_golden_record_of_the_current_format_reads_and_writes_back)
bash tools/check-versions.sh
