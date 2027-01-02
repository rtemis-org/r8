#!/usr/bin/env bash
# Checks that the R package R8, its binding crate r8-r, the Python package
# rtemis-r8, its binding crate, which has the package's own version, and the
# workspace crates rtemis-r8, rtemis-r8-parser, rtemis-r8-macros,
# rtemis-r8-api, and rtemis-r8-io share one major and minor version, that the
# crates require that version of their dependencies, that the binding requires
# rtemis-r8 and rtemis-r8-io at the workspace's version (X.Y.Z), without which
# Cargo builds the release that the binding's lock names and leaves out the
# crates of R8_CRATES_PATH, that rtemis-r8 and
# rtemis-r8-macros pin rtemis-r8-parser at the workspace's version (`=X.Y.Z`),
# so that the derive checks a rule's text with the parser that reads it, and
# that every statement
# of the minimum Rust version names the workspace's `rust-version`. Patch
# versions are independent. It reports whether the
# tree is a release tree: the rtemis-r8, the rtemis-r8-parser, and the rtemis-r8-io of the
# binding's Cargo.lock and of r/src/rust/vendor.tar.xz are the crates.io releases
# of the workspace's version, and every other crate has one version in the two,
# so that `just audit`, which reads the lock, holds for the archive. With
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
python_package=$(sed -n 's/^version = "\(.*\)"$/\1/p' python/pyproject.toml | head -n 1)
python_binding=$(sed -n 's/^version = "\(.*\)"$/\1/p' python/Cargo.toml | head -n 1)
# The version that a lock of Python states for the package of this checkout.
python_locked() { awk -v name="$2" '/^\[\[package\]\]/{f=0} $0 == "name = \"" name "\"" {f=1; next} f && /^version = /{gsub(/"/, "", $3); print $3; exit}' "python/$1"; }
api_req=$(sed -n 's/^rtemis-r8 = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8-api/Cargo.toml)
api_macros_req=$(sed -n 's/^rtemis-r8-macros = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8-api/Cargo.toml)
io_req=$(sed -n 's/^rtemis-r8 = .*version = "\([^"]*\)".*/\1/p' rust/crates/rtemis-r8-io/Cargo.toml)
binding_io_req=$(sed -n "s/^rtemis-r8-io = .*version = '\([^']*\)'.*/\1/p" r/src/rust/Cargo.toml)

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
check "Python package (python/pyproject.toml)" "$python_package"
check "binding crate of Python" "$python_binding"
exact() {
  local name=$1 value=$2 same=${3:-$workspace}
  if [[ "$value" == "$same" ]]; then
    printf '  ok        %-40s %s\n' "$name" "$value"
  else
    printf '  MISMATCH  %-40s %s (expected %s)\n' "$name" "${value:-none}" "$same"
    status=1
  fi
}
exact "binding requirement of rtemis-r8" "$binding_req"
exact "binding requirement of rtemis-r8-io" "$binding_io_req"
# A prerelease of the package is `0.8.0a1` by PEP 440, and that of its crate
# `0.8.0-alpha.1` by Cargo's rules.
cargo_version() { echo "$1" | sed -E -e 's/^([0-9.]+)a([0-9]+)$/\1-alpha.\2/' -e 's/^([0-9.]+)b([0-9]+)$/\1-beta.\2/' -e 's/^([0-9.]+)rc([0-9]+)$/\1-rc.\2/'; }
exact "binding crate of Python, as its package" "$python_binding" "$(cargo_version "$python_package")"
exact "python/uv.lock" "$(python_locked uv.lock rtemis-r8)" "$python_package"
exact "python/Cargo.lock" "$(python_locked Cargo.lock r8-py)" "$python_binding"
check "rtemis-r8 requirement of rtemis-r8-api" "$api_req"
check "rtemis-r8-macros requirement of rtemis-r8-api" "$api_macros_req"
check "rtemis-r8 requirement of rtemis-r8-io" "$io_req"

# The minimum Rust version: `rust-version` of the workspace manifest, which the
# binding crate, the SystemRequirements of the package (as X.Y.Z), the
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
same_msrv "R8 SystemRequirements" "$(grep -oE 'rustc >= [0-9.]+' r/DESCRIPTION | awk '{print $3}')"
same_msrv "README.md" "$(sed -n 's/.*minimum Rust version is \([0-9.]*[0-9]\).*/\1/p' README.md)"

# The rtemis-r8, the rtemis-r8-parser, and the rtemis-r8-io that a build without R8_CRATES_PATH
# compiles: the binding's lock entries, which name crates.io as their source,
# and the vendored copies.
locked_of() { awk -v crate="$1" '$0 == "name = \"" crate "\"" {f=1; next} f && /^version = /{gsub(/"/, "", $3); v=$3} f && /^source = "registry/{print v; exit} /^\[\[package\]\]/{f=0}' r/src/rust/Cargo.lock; }
# A tree whose vendored crates hold no such crate makes tar fail, which
# pipefail would turn into the exit of the script.
vendored_of() { { tar -xJOf r/src/rust/vendor.tar.xz "vendor/$1/Cargo.toml" 2>/dev/null || true; } | sed -n 's/^version = "\(.*\)"$/\1/p' | head -n 1; }
released=1
for crate in rtemis-r8 rtemis-r8-parser rtemis-r8-io; do
  locked=$(locked_of "$crate")
  vendored=$(vendored_of "$crate")
  echo "$crate of a build from crates.io: ${locked:-none} (Cargo.lock), ${vendored:-none} (vendor.tar.xz)"
  if [[ -z "$locked" || "$locked" != "$vendored" || "$locked" != "$workspace" ]]; then
    released=0
  fi
done
# Every crate of crates.io in the lock, and every vendored crate, as "name version".
unpacked=$(mktemp -d)
trap 'rm -rf "$unpacked"' EXIT
tar -xJf r/src/rust/vendor.tar.xz -C "$unpacked"
awk '/^name = /{n=$3} /^version = /{v=$3} /^source = "registry/{gsub(/"/, "", n); gsub(/"/, "", v); print n, v}' r/src/rust/Cargo.lock | sort > "$unpacked/locked"
awk 'FNR == 1 {n=""; v=""} /^name = / && n == "" {n=$3} /^version = / && v == "" {v=$3; gsub(/"/, "", n); gsub(/"/, "", v); print n, v}' "$unpacked"/vendor/*/Cargo.toml | sort > "$unpacked/vendored"
differ=$(diff "$unpacked/locked" "$unpacked/vendored" | sed -n -e 's/^< \(.*\)/  \1 (Cargo.lock alone)/p' -e 's/^> \(.*\)/  \1 (vendor.tar.xz alone)/p' || true)
echo "Vendored crates: $(wc -l < "$unpacked/vendored" | tr -d ' '), those of Cargo.lock: $([[ -z "$differ" ]] && echo yes || echo no)"
if [[ -n "$differ" ]]; then
  echo "$differ"
  released=0
fi
if [[ $released -eq 1 ]]; then
  echo "Release tree: yes"
else
  echo "Release tree: no (just update-crates in r/ locks and vendors the published release)"
  if [[ $release -eq 1 ]]; then
    status=1
  fi
fi
exit $status
