# justfile
# ::r8::
# 2026- EDG rtemis.org

# The stem of the run that the report of progress compares with, the default of
# `bench-tables-progress`.

baseline := "target/bench-baseline/f496ff9/results/f496ff9"

# `just --list` prints a description beside its recipe where it has one line and
# the recipe with its parameters takes at most 50 characters, and `just --usage`
# prints the text of each `[arg]`.
# List available recipes
default:
    @echo 'Available recipes (`just --usage <recipe>` lists the options of one):'
    @just --list --list-heading ''

# The Cargo workspace is in rust/, the R package in r/.

# The allowances of JSON and of host wording, the private names, rustfmt,
# clippy, the documentation with every feature and with the default features,
# the tests, the clippy and the build of `rtemis-r8` for
# wasm32-unknown-emscripten, and the crates of the benchmarks and of the test
# packages. A warning of clippy or of rustdoc is an error.
# Check the workspace crates: allowances, format, clippy, docs, and tests
[working-directory: "rust"]
rust-check: prune check-json check-host-wording check-private-names && ci-wasm32 check-side-crates
    cargo fmt --all --check
    cargo clippy --workspace --all-targets --all-features --locked -- -D warnings
    RUSTDOCFLAGS="-D warnings" cargo doc --workspace --no-deps --all-features --locked
    RUSTDOCFLAGS="-D warnings" cargo doc --workspace --no-deps --locked
    cargo test --workspace --all-features --locked

# The crates of the benchmarks and of the test packages, each its own workspace,
# which no command over rust/ compiles. A crate without a committed lock takes
# the versions of rust/Cargo.lock.
# Compile the crates of the benchmarks and of R's test packages
check-side-crates:
    @for d in $(git ls-files 'bench/*Cargo.toml' 'r/tests/*Cargo.toml' | xargs -n 1 dirname); do \
        locked=--locked; \
        git ls-files --error-unmatch "$d/Cargo.lock" >/dev/null 2>&1 || { cp rust/Cargo.lock "$d/Cargo.lock"; locked=; }; \
        echo "$d"; \
        cargo check --quiet --all-targets --offline $locked --manifest-path "$d/Cargo.toml" --target-dir target/side || exit 1; \
    done

# The Cargo build directories of the repository, each marked by the
# .rustc_info.json that every cargo command writes at its root: target/ and the
# builds under it, the workspace's rust/target, and the directories that an
# editor's checks or a direct cargo command leave in the binding crates and the
# test packages
[private]
build-dirs:
    @find "$PWD" -name .rustc_info.json -not -path '*/node_modules/*' -not -path "$PWD/.git/*" -exec dirname {} \; 2>/dev/null | sort

# List the size of each build directory
target-size:
    @just build-dirs | xargs du -sh 2>/dev/null | sort -h

# Remove the build artifacts older than `days` days from every build directory
# (their profile directories' deps, incremental, build, and .fingerprint), then
# each `debug` and `release` directory that is still larger than `max_gb`
# GB; a later build rebuilds what it needs. The second step leaves a directory
# whose lock a cargo holds, or whose programs run. Each change of a crate leaves
# a new copy of its artifacts, and a day of work can leave tens of GB.
# rust-check, and in r/ install and rust-check, run it first.
[doc("Remove old build artifacts, then build directories over `max_gb` GB")]
prune days="2" max_gb="15":
    @just build-dirs | while read -r d; do \
        find "$d" -type f \( -path '*/debug/*' -o -path '*/release/*' \) \( -path '*/deps/*' -o -path '*/incremental/*' -o -path '*/build/*' -o -path '*/.fingerprint/*' \) -mtime +{{ days }} -delete 2>/dev/null; \
        find "$d" -mindepth 2 -type d -empty \( -path '*/debug/*' -o -path '*/release/*' \) -delete 2>/dev/null; \
        for p in "$d/debug" "$d/release"; do \
            test -d "$p" || continue; \
            gb=$(du -sk "$p" 2>/dev/null | awk '{print int($1 / 1048576)}'); \
            if [ "$gb" -ge {{ max_gb }} ] && ! lsof "$p/.cargo-lock" >/dev/null 2>&1 && ! pgrep -f "$p/" >/dev/null; then \
                echo "Removing $p: $gb GB"; \
                rm -rf "$p"; \
            fi; \
        done; \
    done; true

# Cargo installs into ~/.cargo/bin, which stands on PATH where rustup set it up.
# `just install` in editors/vscode installs the extension, which starts it.
# R8_BUILD_ID, by which a workflow takes the results of an earlier run, is the
# commit of a tree without changes, unless the caller states it. A build of
# another tree has none, and computes the steps of r8's functions in every run.
# Build the shell and install its program r8 in ~/.cargo/bin
[working-directory: "rust"]
install-shell:
    if [ -z "${R8_BUILD_ID:-}" ] && [ -z "$(git status --porcelain)" ]; then \
        R8_BUILD_ID="$(git rev-parse --short=12 HEAD)"; \
    fi; \
    R8_BUILD_ID="${R8_BUILD_ID:-}" cargo install --locked --path crates/rtemis-r8-shell

# Format the workspace crates
[working-directory: "rust"]
rust-format:
    cargo fmt --all

# The minimum Rust version: `rust-version` of the workspace manifest, which
# tools/check-versions.sh compares with every other statement of it
msrv_version := `sed -n 's/^rust-version = "\(.*\)"$/\1/p' rust/Cargo.toml`
# The local crates, which the binding builds of `msrv` patch in
crates := justfile_directory() / "rust" / "crates"

# The binding crate is built in the release profile, for x86_64 Linux and for
# the host.
# Test the crates and build the binding with the minimum Rust version
msrv: msrv-workspace msrv-bindings

# The shell's and the browser's crates state a later minimum version of their own.
[private]
[working-directory: "rust"]
msrv-workspace:
    cargo +{{ msrv_version }} test --workspace --exclude rtemis-r8-shell --exclude rtemis-r8-web --all-features --locked

# The library build of the R package build, written to target/msrv, twice. The
# build for x86_64 Linux, with the oracle as in CI, leaves out Parquet: a static
# library needs no linker, so any host builds it, and LLVM writes ELF objects
# for the target, as on CRAN's and CI's Linux machines; at rustc 1.88 that build
# fails in LLVM's assembler ("Undefined temporary symbol"). The build for the
# host holds Parquet, whose crate zstd-sys compiles C, which a build for another
# target compiles with that target's C compiler; CI's job "Install with the
# minimum Rust version" installs the source package on Linux, Parquet included.
# tools/cargo-locked.sh saves Cargo.lock before the patched build and restores
# it after, holding the lock directory src/rust/.cargo-lock.d of the binding so
# that builds running at the same time take turns.
[private]
msrv-bindings:
    rustup target add x86_64-unknown-linux-gnu --toolchain {{ msrv_version }}
    cd r/src/rust && sh ../../tools/cargo-locked.sh . cargo +{{ msrv_version }} build --lib --release --no-default-features --features oracle --target x86_64-unknown-linux-gnu --target-dir "{{ justfile_directory() }}/target/msrv" --config 'patch.crates-io.rtemis-r8.path="{{ crates }}/rtemis-r8"' --config 'patch.crates-io.rtemis-r8-io.path="{{ crates }}/rtemis-r8-io"'
    cd r/src/rust && sh ../../tools/cargo-locked.sh . cargo +{{ msrv_version }} build --lib --release --target-dir "{{ justfile_directory() }}/target/msrv" --config 'patch.crates-io.rtemis-r8.path="{{ crates }}/rtemis-r8"' --config 'patch.crates-io.rtemis-r8-io.path="{{ crates }}/rtemis-r8-io"'

# The versions, `rust-check`, and the Rust checks of the binding crate, with the
# toolchain of rust/rust-toolchain.toml.
# Run the checks that CI requires of a push
ci: check-versions check-json check-host-wording rust-check
    cd r && just rust-check

# The lint `arithmetic_overflow` runs with code generation, which clippy
# skips: a shift past 31 bits of a usize passes clippy and fails the build, so
# the recipe builds the library as well.
[private]
[working-directory: "rust"]
ci-wasm32:
    cargo clippy -p rtemis-r8 -p rtemis-r8-tests --all-features --all-targets --target wasm32-unknown-emscripten --locked -- -D warnings
    cargo clippy -p rtemis-r8-io --features parquet --all-targets --target wasm32-unknown-emscripten --locked -- -D warnings
    cargo clippy -p rtemis-r8-web --target wasm32-unknown-emscripten --locked -- -D warnings
    cargo build -p rtemis-r8 --lib --all-features --target wasm32-unknown-emscripten --locked
    cargo build -p rtemis-r8-io --lib --features parquet --target wasm32-unknown-emscripten --locked

# Branches: devel is the development line, where the binding builds against
# this checkout's crates; main is the release line, whose binding builds from
# the crates.io release of rtemis-r8 in r/src/rust/vendor.tar.xz, as
# r-universe and CRAN build it. A release:
#   just release-check     on devel, then commit
#   just publish-crates    publishes the workspace crates
#   just update-crates     in r/: locks and vendors them, then commit
#   just release           merges devel into main and tags it
# `just open-version X.Y.Z` opens the next version on devel, in the step of the
# change that needs it. A change of the IR, the declaration record, the `.r8d`
# layout, or the C ABI, or a breaking change of a crate's public API, opens the
# next minor version; any other change of a crate opens the next patch version;
# a change of the R package alone stays under X.Y.Z.9000. The workspace crates,
# the binding crates, R8, and the Python package share the major and minor
# version (`just check-versions`).

# Each source file of the crates, the bindings, and the R package that
# tools/json-allow.tsv does not list as a document uses JSON on at most its
# allowance of lines.
# Check that R8 uses JSON for its documents alone
[arg("args", help="""
any of:
    --lower  write the lower counts after a change removes uses of JSON""")]
check-json *args:
    python3 tools/test-check-json.py
    python3 tools/check-json.py {{ args }}

# Each file of host code (R, the bindings, Python, and C) holds at most its
# allowance of lines of wording, and each host its totals of wording,
# descriptions, raises, and codes (tools/host-wording-allow.tsv).
# Check that host code holds no more wording than its allowance
[arg("args", help="""
one of:
    --lower           write the lower counts
    --report          print each host's counts against main
    --show <file>...  list each line of wording""")]
check-host-wording *args:
    python3 tools/test-check-host-wording.py
    python3 tools/check-host-wording.py {{ args }}

# The patterns of a private name, and the lines that pass, are in the script.
# Check that no tracked file names a private document or path
check-private-names:
    python3 tools/test-check-private-names.py
    python3 tools/check-private-names.py

# The runners write what it reads: `cargo test` in rust/, and `just test` in r/ and
# in python/.
# Compare the hosts' runs of the conformance corpus
[arg("hosts", help="rust, R, or python; every host by default")]
check-hosts *hosts:
    python3 tools/test-check-hosts.py
    python3 tools/check-hosts.py {{ hosts }}

# Reports whether the tree is a release tree.
# Check that the crates and the R package share a major and minor version
check-versions:
    bash tools/check-versions.sh

# Writes the version of every crate and R package, the requirements between
# them, the locks of rust/ and python/, and a heading in NEWS.md.
# Open version X.Y.Z on devel
open-version version:
    bash tools/open-version.sh {{ version }}

# Needs the network, and cargo-audit, npm, and uv. An accepted advisory stands in
# tools/advisories-accepted.tsv with its date and reason.
# Check every locked dependency against the security advisories
audit:
    python3 tools/test-audit.py
    python3 tools/audit.py

# The security advisories, the versions, `rust-check`, `msrv`, a dry run of the
# publication, R CMD check --as-cran against this checkout's crates, the load
# time of R8, and the tests of protection under gctorture(TRUE).
# Run every check that a release passes before the crates are published
release-check: audit check-versions _r-format rust-check msrv
    just _publish --dry-run --allow-dirty
    cd r && R8_ORACLE= just check --as-cran
    cd r && just load-time
    cd r && just test-gctorture

# The tree is committed. `just update-crates` in r/ follows.
# Run `release-check`, then publish the workspace crates to crates.io
publish-crates: _committed release-check
    just _committed
    just _publish

_committed:
    @git diff --quiet && git diff --cached --quiet || (echo "Commit the working tree before publishing." && exit 1)

_r-format:
    cd r && just format-check

# `cargo publish --workspace` in a new target directory. Each crate is verified
# against the packaged copies of the crates it requires, which Cargo builds as
# registry crates and identifies by name and version alone; in rust/target, the
# build of an earlier run of the same version stands for the current sources.
[working-directory: "rust"]
_publish *args:
    t=$(mktemp -d) && CARGO_TARGET_DIR="$t" cargo publish --workspace {{ args }}; s=$?; rm -rf "$t"; exit $s

# Runs on devel, from a committed release tree whose checks on GitHub have
# passed. GitHub's rule "protect main" takes a change of main from a pull request
# alone, so devel is merged by the open one, or by a new one, with a merge commit,
# which keeps the tagged commit in main. The tag follows the merge: a merge that
# GitHub refuses leaves no tag, and the recipe can run again.
# Merge devel into main by a pull request, then tag the release
release:
    #!/usr/bin/env bash
    set -euo pipefail
    test "$(git rev-parse --abbrev-ref HEAD)" = devel || { echo "Release from devel."; exit 1; }
    git diff --quiet && git diff --cached --quiet || { echo "Commit the working tree before releasing."; exit 1; }
    bash tools/check-versions.sh --release
    tag="v$(sed -n 's/^Version: *//p' r/DESCRIPTION)"
    head=$(git rev-parse HEAD)
    ! git rev-parse -q --verify "refs/tags/$tag" > /dev/null || { echo "The tag $tag exists."; exit 1; }
    git push origin devel
    # GitHub's checks of the commit, which hold the versions of R and the
    # systems that this machine lacks.
    runs=$(gh run list --commit "$head" --branch devel --json workflowName,status,conclusion --jq '.[] | [.workflowName, .status, .conclusion] | @tsv')
    for w in "R CI" "Rust CI"; do
      grep -q "^$w	" <<< "$runs" || { echo "GitHub has no run of '$w' on ${head:0:8}: wait for it, then release."; exit 1; }
    done
    bad=$(awk -F'\t' '$2 != "completed" || $3 != "success"' <<< "$runs")
    [ -z "$bad" ] || { echo "GitHub's checks of ${head:0:8} have not all passed:"; echo "$bad"; exit 1; }
    pr=$(gh pr list --base main --head devel --state open --json number --jq '.[0].number // empty')
    [ -n "$pr" ] || pr=$(basename "$(gh pr create --base main --head devel --title "$tag" --body "Release $tag")")
    gh pr merge "$pr" --merge --match-head-commit "$head"
    git tag -m "$tag" "$tag" "$head"
    git push origin "$tag"

# The benchmark is in bench/.
# Run the benchmark on the committed tree, and print its tables
bench:
    sh bench/bench.sh

# Copies the results and the provenance of the run of `commit`, HEAD by default,
# which the chapter benchmarks.qmd renders.
# Copy a run of `bench` into the R8 user guide
[arg("commit", help="the commit of the run, HEAD by default")]
[arg("docs", help="the directory of the guide")]
bench-publish docs commit="": (_bench-publish docs if commit == "" { `git rev-parse --short HEAD` } else { commit })

_bench-publish docs commit:
    test -f "bench/results/{{ commit }}.jsonl"
    test -f "bench/results/{{ commit }}.meta.json" || Rscript --vanilla bench/meta.R "{{ commit }}"
    test -f "bench/results/{{ commit }}.code.json" || Rscript --vanilla bench/code.R "{{ commit }}"
    mkdir -p {{ docs }}/_data
    cp "bench/results/{{ commit }}.jsonl" {{ docs }}/_data/bench.jsonl
    cp "bench/results/{{ commit }}.meta.json" {{ docs }}/_data/bench-meta.json
    cp "bench/results/{{ commit }}.code.json" {{ docs }}/_data/bench-code.json
    @echo "Published the run of {{ commit }}; clear {{ docs }}/_freeze/benchmarks and render the guide."

# The benchmark is in bench/tables/ and runs on a release build of the tree.
# bench.sh passes every other `key=value` argument to run.R.
# Run the benchmark of table operations, and print its tables
[arg("args", help="""
any of:
    quick              run the tier `quick`
    peers              run the tier `peers`, beside base R and data.table
    library=<library>  run against an installed library, without a build
    label=<label>      name the run, which uncommitted changes require
    out=<directory>    write the run there, which uncommitted changes require""")]
bench-tables *args:
    sh bench/tables/bench.sh {{ args }}

# Runs bench/wide.R, about a minute, on tables of 1,000, 4,000, and 16,000
# columns against an installed library, and fails where a call's time at 16,000
# columns exceeds 6 times its time at 4,000.
# Time the table functions on tables of up to 16,000 columns
bench-wide library="":
    R_LIBS="{{ library }}" Rscript bench/wide.R

# The benchmark is in bench/files/ and runs on a release build of the tree.
# bench.sh passes every other `key=value` argument to run.R.
# Run the benchmark of R8's data file, and print its tables
[arg("args", help="""
any of:
    quick              run the tier `quick`
    library=<library>  run against an installed library, without a build
    label=<label>      name the run, which uncommitted changes require
    out=<directory>    write the run there, which uncommitted changes require""")]
bench-files *args:
    sh bench/files/bench.sh {{ args }}

# Renders bench/files/report.qmd under `out`. `stem` is the stem of the run's
# files.
# Render the report of a run of `bench-files` as a local HTML file
bench-files-report stem out="target/bench-files":
    test -f "{{ stem }}.files.jsonl"
    mkdir -p {{ out }}
    R8_BENCH_STEM="$(cd "$(dirname '{{ stem }}')" && pwd)/$(basename '{{ stem }}')" quarto render bench/files/report.qmd --output-dir "$(cd {{ out }} && pwd)"

# Writes the chapter benchmarks-files.qmd, and the run's files as
# _data/bench-files.jsonl and _data/bench-files-meta.json. `stem` is the stem of
# the run's files.
# Write the report of a run of `bench-files` into the R8 user guide
bench-files-publish stem docs:
    test -f "{{ stem }}.files.jsonl"
    mkdir -p {{ docs }}/_data
    cp "{{ stem }}.files.jsonl" {{ docs }}/_data/bench-files.jsonl
    cp "{{ stem }}.files.meta.json" {{ docs }}/_data/bench-files-meta.json
    { printf -- '---\ntitle: "Files"\ncrossrefs-hover: false\n---\n\n<!-- Written by `just bench-files-publish` from bench/files/report.qmd in the R8 repository, where it is edited. -->\n'; awk '/^---$/ && n < 2 { n++; next } n >= 2 { print }' bench/files/report.qmd; } > {{ docs }}/benchmarks-files.qmd

# The benchmark is in bench/import-ir/, its release builds are under
# target/bench-import, and HEAD is the default commit. The environment gives
# PASSES, RUNS, and ROUNDS.
# Time the import of the corpus's IR documents at each commit given
bench-import-ir *commits:
    sh bench/import-ir.sh {{ commits }}

# bench/tables/install.sh states what each build holds.
# Install a release build of R8 into a library for `bench-tables-compare`
[arg("mode", help="warm by default, or cold to build from an empty directory and time it")]
[arg("checks", help="""
one of:
    checked    build with R8's checks, the default
    unchecked  build with checks that report no problem
    counted    count the allocations of a call""")]
bench-tables-install library mode="" checks="":
    sh bench/tables/install.sh {{ library }} "{{ mode }}" "{{ checks }}"

# bench/tables/compare.R states the other arguments and the limits of each tier.
# Compare the R8 of two libraries on the benchmark of table operations
[arg("args", help="""
the first three, and a tier:
    baseline=<library>   the library of the first build
    candidate=<library>  the library of the second build
    out=<stem>           the stem of the files that the run writes
    quick                run the tier `quick`
    gate                 run the tier `gate`, every table function
    maps                 run the tier `maps`, small maps beside collapse
    maps=wide            run the map over 50 columns beside collapse""")]
bench-tables-compare *args:
    Rscript --vanilla bench/tables/compare.R {{ args }}

# Runs the tier `quick`, R8 alone, against the library, adds it to
# target/bench-tables/progress as `label`, and renders the report.
# Add an installed library to the report of progress, in about 80 s
bench-tables-progress library label stem=baseline:
    sh bench/tables/bench.sh quick library={{ library }} label={{ label }} out=target/bench-tables/progress
    just bench-tables-report {{ stem }}

# Runs the tier `peers` at 10^6 rows against the library into
# target/bench-tables/peers/<label>, and renders the report from it.
# Compare an installed R8 with base R and data.table, in about 5 minutes
bench-tables-peers library label:
    sh bench/tables/bench.sh peers library={{ library }} label={{ label }} out=target/bench-tables/peers
    just bench-tables-report target/bench-tables/peers/{{ label }}-peers

# Writes the chapter benchmarks-tables.qmd, and the run's files as
# _data/bench-tables.jsonl and _data/bench-tables-meta.json. `stem` is the stem
# of the run's files.
# Write the report of a run of `bench-tables` into the R8 user guide
bench-tables-publish stem docs:
    test -f "{{ stem }}.tables.jsonl"
    mkdir -p {{ docs }}/_data
    cp "{{ stem }}.tables.jsonl" {{ docs }}/_data/bench-tables.jsonl
    cp "{{ stem }}.tables.meta.json" {{ docs }}/_data/bench-tables-meta.json
    { printf -- '---\ntitle: "Table operations"\ncrossrefs-hover: false\n---\n\n<!-- Written by `just bench-tables-publish` from bench/tables/report.qmd in the R8 repository, where it is edited. -->\n'; awk '/^---$/ && n < 2 { n++; next } n >= 2 { print }' bench/tables/report.qmd; } > {{ docs }}/benchmarks-tables.qmd

# Renders bench/tables/report.qmd under `out`. `stem` is the stem of the run's
# files.
# Render the report of a run of `bench-tables` as a local HTML file
bench-tables-report stem out="target/bench-tables":
    test -f "{{ stem }}.tables.jsonl"
    mkdir -p {{ out }}
    R8_BENCH_STEM="$(cd "$(dirname '{{ stem }}')" && pwd)/$(basename '{{ stem }}')" R8_BENCH_PROGRESS="$PWD/target/bench-tables/progress" quarto render bench/tables/report.qmd --output-dir "$(cd {{ out }} && pwd)"
