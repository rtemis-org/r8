#!/usr/bin/env bash
# Checks that the R packages R8 and R8.io, their binding crates r8-r and r8-io-r,
# and the workspace crates rtemis-r8, rtemis-r8-parser, rtemis-r8-macros,
# rtemis-r8-api, and rtemis-r8-io share one major and minor version, that the binding and the
# crates require that version of their dependencies, that rtemis-r8 and
# rtemis-r8-macros pin rtemis-r8-parser at the workspace's version (`=X.Y.Z`),
# so that the derive checks a rule's text with the parser that reads it, and
# that every statement
# of the minimum Rust version names the workspace's `rust-version`. Patch
# versions are independent. It reports whether the
# tree is a release tree: the rtemis-r8 and the rtemis-r8-parser of the
# binding's Cargo.lock and of r/src/rust/vendor.tar.xz are crates.io releases
# of that version. With
# --release, it also fails when the tree is not a release tree. Run from the
# repository root.
set -euo pipefail

release=0
if [[ "${1:-}" == "--release" ]]; then
  release=1
fi

major_minor() { echo "$1" | cut -d. -f1,2; }

workspace=$(sed -n 's/^version = "\(.*\)"$/\1/p' rust/Cargo.toml | head -n 1)
macros_req=$(sed -n 's/^rtemis-r8-macros = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8/Cargo.toml)
parser_req=$(sed -n 's/^rtemis-r8-parser = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8/Cargo.toml)
macros_parser_req=$(sed -n 's/^rtemis-r8-parser = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8-macros/Cargo.toml)
r_package=$(sed -n 's/^Version: *//p' r/DESCRIPTION)
binding=$(sed -n "s/^version = '\(.*\)'$/\1/p" r/src/rust/Cargo.toml | head -n 1)
# A requirement is written `rtemis-r8 = '0.6'`, or as a table with `version`
# where it names features.
binding_req=$(sed -n -e "s/^rtemis-r8 = '\(.*\)'$/\1/p" -e "s/^rtemis-r8 = {.*version = '\([^']*\)'.*/\1/p" r/src/rust/Cargo.toml)
api_req=$(sed -n 's/^rtemis-r8 = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8-api/Cargo.toml)
api_macros_req=$(sed -n 's/^rtemis-r8-macros = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8-api/Cargo.toml)
io_req=$(sed -n 's/^rtemis-r8 = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8-io/Cargo.toml)
io_package=$(sed -n 's/^Version: *//p' r-io/DESCRIPTION)
io_binding=$(sed -n "s/^version = '\(.*\)'$/\1/p" r-io/src/rust/Cargo.toml | head -n 1)
io_binding_req=$(sed -n -e "s/^rtemis-r8 = '\(.*\)'$/\1/p" -e "s/^rtemis-r8 = {.*version = '\([^']*\)'.*/\1/p" r-io/src/rust/Cargo.toml)
io_binding_io_req=$(sed -n "s/^rtemis-r8-io = .*version = '\([^']*\)'.*/\1/p" r-io/src/rust/Cargo.toml)
io_r8=$(sed -n 's/^ *R8 (>= \([^)]*\)).*/\1/p' r-io/DESCRIPTION)

expected=$(major_minor "$workspace")
status=0
check() {
  local name=$1 value=$2 found
  found=$(major_minor "$value")
  if [[ "$found" == "$expected" ]]; then
    printf '  ok        %-40s %s\n' "$name" "$value"
  else
    printf '  MISMATCH  %-40s %s (expected %s)\n' "$name" "$value" "$expected"
    status=1
  fi
}

echo "Major and minor version: $expected (rust/Cargo.toml, workspace)"
check "rtemis-r8-macros requirement of rtemis-r8" "$macros_req"
pinned() {
  local name=$1 value=$2
  check "$name" "${value#=}"
  if [[ "$value" == "=$workspace" ]]; then
    printf '  ok        %-40s %s\n' "$name, pinned" "$value"
  else
    printf '  MISMATCH  %-40s %s (expected =%s)\n' "$name, pinned" "$value" "$workspace"
    status=1
  fi
}
pinned "rtemis-r8-parser requirement of rtemis-r8" "$parser_req"
pinned "rtemis-r8-parser requirement of rtemis-r8-macros" "$macros_parser_req"
check "R package R8 (r/DESCRIPTION)" "$r_package"
check "binding crate r8-r" "$binding"
check "binding requirement of rtemis-r8" "$binding_req"
check "rtemis-r8 requirement of rtemis-r8-api" "$api_req"
check "rtemis-r8-macros requirement of rtemis-r8-api" "$api_macros_req"
check "rtemis-r8 requirement of rtemis-r8-io" "$io_req"
check "R package R8.io (r-io/DESCRIPTION)" "$io_package"
check "R8 requirement of R8.io" "$io_r8"
check "binding crate r8-io-r" "$io_binding"
check "r8-io-r requirement of rtemis-r8" "$io_binding_req"
check "r8-io-r requirement of rtemis-r8-io" "$io_binding_io_req"

# The minimum Rust version: `rust-version` of the workspace manifest, which the
# binding crates, the SystemRequirements of both packages (as X.Y.Z), the
# README, and CI's msrv jobs state.
full_version() { if [[ "$1" =~ ^[0-9]+\.[0-9]+$ ]]; then echo "$1.0"; else echo "$1"; fi; }
msrv=$(sed -n 's/^rust-version = "\(.*\)"$/\1/p' rust/Cargo.toml | head -n 1)
echo "Minimum Rust version: $msrv (rust/Cargo.toml, workspace)"
same_msrv() {
  local name=$1 value=$2
  if [[ "$(full_version "$value")" == "$(full_version "$msrv")" ]]; then
    printf '  ok        %-40s %s\n' "$name" "$value"
  else
    printf '  MISMATCH  %-40s %s (expected %s)\n' "$name" "${value:-none}" "$msrv"
    status=1
  fi
}
same_msrv "binding crate r8-r" "$(sed -n "s/^rust-version = '\(.*\)'$/\1/p" r/src/rust/Cargo.toml)"
same_msrv "binding crate r8-io-r" "$(sed -n "s/^rust-version = '\(.*\)'$/\1/p" r-io/src/rust/Cargo.toml)"
same_msrv "R8 SystemRequirements" "$(grep -oE 'rustc >= [0-9.]+' r/DESCRIPTION | awk '{print $3}')"
same_msrv "R8.io SystemRequirements" "$(grep -oE 'rustc >= [0-9.]+' r-io/DESCRIPTION | awk '{print $3}')"
same_msrv "README.md" "$(sed -n 's/.*minimum Rust version is \([0-9.]*[0-9]\).*/\1/p' README.md)"

# The rtemis-r8 and the rtemis-r8-parser that a build without R8_CRATES_PATH
# compiles: the binding's lock entries, which name crates.io as their source,
# and the vendored copies.
locked_of() { awk -v crate="$1" '$0 == "name = \"" crate "\"" {f=1; next} f && /^version = /{gsub(/"/, "", $3); v=$3} f && /^source = "registry/{print v; exit} /^\[\[package\]\]/{f=0}' r/src/rust/Cargo.lock; }
# A tree whose vendored crates hold no such crate makes tar fail, which
# pipefail would turn into the exit of the script.
vendored_of() { { tar -xJOf r/src/rust/vendor.tar.xz "vendor/$1/Cargo.toml" 2>/dev/null || true; } | sed -n 's/^version = "\(.*\)"$/\1/p' | head -n 1; }
released=1
for crate in rtemis-r8 rtemis-r8-parser; do
  locked=$(locked_of "$crate")
  vendored=$(vendored_of "$crate")
  echo "$crate of a build from crates.io: ${locked:-none} (Cargo.lock), ${vendored:-none} (vendor.tar.xz)"
  if [[ -z "$locked" || "$locked" != "$vendored" || "$(major_minor "$locked")" != "$expected" ]]; then
    released=0
  fi
done
if [[ $released -eq 1 ]]; then
  echo "Release tree: yes"
else
  echo "Release tree: no (just update-crates in r/ locks and vendors the published release)"
  if [[ $release -eq 1 ]]; then
    status=1
  fi
fi
exit $status
