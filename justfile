# justfile
# ::r8::
# 2026- EDG rtemis.org

# List available recipes
default:
    @just --list

# The Cargo workspace is in rust/, the R package in r/.

# The checks of the allowances of JSON and of host wording, rustfmt check, clippy with warnings as errors, the documentation of the workspace crates with warnings as errors, with every feature and with the default features, their tests, and the clippy of `rtemis-r8` with its tests and its build for wasm32-unknown-emscripten
[working-directory: "rust"]
rust-check: prune check-json check-host-wording && ci-wasm32
    cargo fmt --all --check
    cargo clippy --workspace --all-targets --all-features --locked -- -D warnings
    RUSTDOCFLAGS="-D warnings" cargo doc --workspace --no-deps --all-features --locked
    RUSTDOCFLAGS="-D warnings" cargo doc --workspace --no-deps --locked
    cargo test --workspace --all-features --locked

# The Cargo build directories of the repository, each marked by the
# .rustc_info.json that every cargo command writes at its root: target/ and the
# builds under it, the workspace's rust/target, and the directories that an
# editor's checks or a direct cargo command leave in the binding crates and the
# test packages
[private]
build-dirs:
    @find . -name .rustc_info.json -not -path '*/node_modules/*' -not -path './.git/*' -exec dirname {} \; 2>/dev/null | sort

# The size of each build directory
target-size:
    @just build-dirs | xargs du -sh 2>/dev/null | sort -h

# Remove the build artifacts older than `days` days from every build directory
# (their profile directories' deps, incremental, build, and .fingerprint), then
# each `debug` and `release` directory that is still larger than `max_gb`
# GB; a later build rebuilds what it needs. The second step waits for a run
# during which no cargo or rustc is active. Each change of a crate leaves a new
# copy of its artifacts, and a day of work can leave tens of GB. rust-check, and
# in r/ install and rust-check, run it first.
[doc("Remove the build artifacts older than `days` days, and each profile directory larger than `max_gb` GB")]
prune days="2" max_gb="15":
    @just build-dirs | while read -r d; do \
        find "$d" -type f \( -path '*/debug/*' -o -path '*/release/*' \) \( -path '*/deps/*' -o -path '*/incremental/*' -o -path '*/build/*' -o -path '*/.fingerprint/*' \) -mtime +{{ days }} -delete 2>/dev/null; \
        find "$d" -mindepth 2 -type d -empty \( -path '*/debug/*' -o -path '*/release/*' \) -delete 2>/dev/null; \
        for p in "$d/debug" "$d/release"; do \
            test -d "$p" || continue; \
            gb=$(du -sk "$p" 2>/dev/null | awk '{print int($1 / 1048576)}'); \
            if [ "$gb" -ge {{ max_gb }} ] && ! pgrep -x 'cargo|rustc' >/dev/null; then \
                echo "Removing $p: $gb GB"; \
                rm -rf "$p"; \
            fi; \
        done; \
    done; true

# Format the workspace crates
[working-directory: "rust"]
rust-format:
    cargo fmt --all

# The minimum Rust version: `rust-version` of the workspace manifest, which
# tools/check-versions.sh compares with every other statement of it
msrv_version := `sed -n 's/^rust-version = "\(.*\)"$/\1/p' rust/Cargo.toml`
# The local crates, which the binding builds of `msrv` patch in
crates := justfile_directory() / "rust" / "crates"

# Test the workspace crates with the minimum Rust version, and build the binding crate with it in the release profile, for x86_64 Linux and for the host
msrv: msrv-workspace msrv-bindings

[private]
[working-directory: "rust"]
msrv-workspace:
    cargo +{{ msrv_version }} test --workspace --all-features --locked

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

# The checks that CI gates a push on, with the toolchain of rust/rust-toolchain.toml: versions, the workspace's checks and its clippy for wasm32-unknown-emscripten, and the Rust checks of the binding crate
ci: check-versions check-json check-host-wording rust-check
    cd r && just rust-check

# The lint `arithmetic_overflow` runs with code generation, which clippy
# skips: a shift past 31 bits of a usize passes clippy and fails the build, so
# the recipe builds the library as well.
[private]
[working-directory: "rust"]
ci-wasm32:
    cargo clippy -p rtemis-r8 --all-features --all-targets --target wasm32-unknown-emscripten --locked -- -D warnings
    cargo build -p rtemis-r8 --lib --all-features --target wasm32-unknown-emscripten --locked

# Branches: devel is the development line, where the binding builds against
# this checkout's crates; main is the release line, whose binding builds from
# the crates.io release of rtemis-r8 in r/src/rust/vendor.tar.xz, as
# r-universe and CRAN build it. A release:
#   just release-check     on devel, then commit
#   just publish-crates    publishes the workspace crates
#   just update-crates     in r/: locks and vendors them, then commit
#   just release           fast-forwards main to devel and tags it
# `just open-version X.Y.0` opens the next version on devel, in the step of the
# first change after a release that touches a crate, the IR, the declaration
# record, or the C ABI; a change of R code alone stays under X.Y.Z.9000. Before
# 1.0, a new record format, a new ABI version, and a changed or removed IR member
# open a new minor version. The workspace crates, the binding crate, and R8
# share the major and minor version (`just check-versions`).

# Check that R8 uses JSON for its documents alone: each source file of the crates, the bindings, and the R package that is not listed as a document file uses JSON on at most its allowance of lines (tools/json-allow.tsv); `--lower` writes the lower counts after a change removes uses of JSON
check-json *args:
    python3 tools/test-check-json.py
    python3 tools/check-json.py {{ args }}

# Check that each file of host code (R, the bindings, Python, and C) holds at most its allowance of lines of wording, and each host its totals of wording, descriptions, raises, and codes (tools/host-wording-allow.tsv); `--lower` writes the lower counts, `--report` prints each host's counts, its lines of code among them, against main, and `--show <file>...` lists each line of wording
check-host-wording *args:
    python3 tools/test-check-host-wording.py
    python3 tools/check-host-wording.py {{ args }}

# Check that the R package, its binding crate, and the workspace crates share a major and minor version, and report whether the tree is a release tree
check-versions:
    bash tools/check-versions.sh

# Open version X.Y.Z on devel: every crate and R package version, the requirements between them, and a NEWS.md heading
open-version version:
    bash tools/open-version.sh {{ version }}

# Checks before publishing: versions, the workspace's checks and MSRV, a publish dry run, and R CMD check --as-cran against this checkout's crates
release-check: check-versions rust-check msrv
    just _publish --dry-run --allow-dirty
    cd r && R8_ORACLE= just check --as-cran
    cd r && just load-time
    cd r && just test-gctorture

# Publish the workspace crates to crates.io from a committed tree; then run `just update-crates` in r/
publish-crates: release-check
    @git diff --quiet && git diff --cached --quiet || (echo "Commit the working tree before publishing." && exit 1)
    just _publish

# `cargo publish --workspace` in a new target directory. Each crate is verified
# against the packaged copies of the crates it requires, which Cargo builds as
# registry crates and identifies by name and version alone; in rust/target, the
# build of an earlier run of the same version stands for the current sources.
[working-directory: "rust"]
_publish *args:
    t=$(mktemp -d) && CARGO_TARGET_DIR="$t" cargo publish --workspace {{ args }}; s=$?; rm -rf "$t"; exit $s

# Fast-forward main to devel and tag the release, from a committed release tree on devel
release:
    @test "$(git rev-parse --abbrev-ref HEAD)" = devel || (echo "Release from devel." && exit 1)
    @git diff --quiet && git diff --cached --quiet || (echo "Commit the working tree before releasing." && exit 1)
    bash tools/check-versions.sh --release
    git tag "v$(sed -n 's/^Version: *//p' r/DESCRIPTION)"
    git push origin devel devel:main "v$(sed -n 's/^Version: *//p' r/DESCRIPTION)"

# Run the benchmark (bench/) on the committed tree and print its tables
bench:
    sh bench/bench.sh

# Copy a run's results and provenance into the R8 user guide, whose chapter benchmarks.qmd renders them (default: the run of HEAD)
bench-publish docs="~/Docs/docs-rtemis/src/r/r8" commit=`git rev-parse --short HEAD`:
    test -f "bench/results/{{ commit }}.jsonl"
    test -f "bench/results/{{ commit }}.meta.json" || Rscript --vanilla bench/meta.R "{{ commit }}"
    test -f "bench/results/{{ commit }}.code.json" || Rscript --vanilla bench/code.R "{{ commit }}"
    mkdir -p {{ docs }}/_data
    cp "bench/results/{{ commit }}.jsonl" {{ docs }}/_data/bench.jsonl
    cp "bench/results/{{ commit }}.meta.json" {{ docs }}/_data/bench-meta.json
    cp "bench/results/{{ commit }}.code.json" {{ docs }}/_data/bench-code.json
    @echo "Published the run of {{ commit }}; clear {{ docs }}/_freeze/benchmarks and render with just render-r8 in docs-rtemis."

# Run the benchmark of table operations (bench/tables/) on a release build of the tree and print its tables; `just bench-tables quick` runs the tier `quick`; with uncommitted changes, give label=<label> out=<directory>
bench-tables *args:
    sh bench/tables/bench.sh {{ args }}

# Time R8's table functions on tables of 1,000, 4,000, and 16,000 columns (bench/wide.R, about a minute) against an installed library, and fail where a call's time at 16,000 columns exceeds 6 times its time at 4,000: just bench-wide [library]
bench-wide library="":
    R_LIBS="{{ library }}" Rscript bench/wide.R

# Run the benchmark of R8's data file (bench/files/) on a release build of the tree and print its tables; `just bench-files quick` runs the tier `quick`; with uncommitted changes, give label=<label> out=<directory>
bench-files *args:
    sh bench/files/bench.sh {{ args }}

# Render the report of a run of the benchmark of files (the stem of its files) from bench/files/report.qmd into a local HTML file under out
bench-files-report stem out="target/bench-files":
    test -f "{{ stem }}.files.jsonl"
    mkdir -p {{ out }}
    R8_BENCH_STEM="$(cd "$(dirname '{{ stem }}')" && pwd)/$(basename '{{ stem }}')" quarto render bench/files/report.qmd --output-dir "$(cd {{ out }} && pwd)"

# Write the report of a run of the benchmark of files (the stem of its files) into the R8 user guide as the chapter benchmarks-files.qmd, with the run's files as the guide's _data/bench-files.jsonl and _data/bench-files-meta.json
bench-files-publish stem docs="~/Docs/docs-rtemis/src/r/r8":
    test -f "{{ stem }}.files.jsonl"
    mkdir -p {{ docs }}/_data
    cp "{{ stem }}.files.jsonl" {{ docs }}/_data/bench-files.jsonl
    cp "{{ stem }}.files.meta.json" {{ docs }}/_data/bench-files-meta.json
    { printf -- '---\ntitle: "Files"\ncrossrefs-hover: false\n---\n\n<!-- Written by `just bench-files-publish` from bench/files/report.qmd in the R8 repository, where it is edited. -->\n'; awk '/^---$/ && n < 2 { n++; next } n >= 2 { print }' bench/files/report.qmd; } > {{ docs }}/benchmarks-files.qmd

# Time the import of the corpus's IR documents (bench/import-ir/) at each commit given, HEAD by default, built in release under target/bench-import; PASSES, RUNS, and ROUNDS in the environment: just bench-import-ir [commit ...]
bench-import-ir *commits:
    sh bench/import-ir.sh {{ commits }}

# Install the release build of R8 into a library for bench-tables-compare; mode=cold builds from an empty Cargo target directory and times it; checks=unchecked builds R8 whose checks of values report no problem, to measure their time
bench-tables-install library mode="warm" checks="checked":
    sh bench/tables/install.sh {{ library }} {{ mode }} {{ checks }}

# Compare R8 in two libraries on the table benchmark: baseline=<library> candidate=<library> out=<stem>, and `quick` for the tier `quick` or `gate` for the tier `gate`, every table function
bench-tables-compare *args:
    Rscript --vanilla bench/tables/compare.R {{ args }}

# Run the tier `quick` of the table benchmark (R8 alone, about 80 s) against an installed library, add it to the progress under target/bench-tables/progress as <label>, and render the report: just bench-tables-progress <library> <label>
bench-tables-progress library label stem="target/bench-baseline/f496ff9/results/f496ff9":
    sh bench/tables/bench.sh quick library={{ library }} label={{ label }} out=target/bench-tables/progress
    just bench-tables-report {{ stem }}

# Run the tier `peers` of the table benchmark (R8 beside base R and data.table at 10^6 rows, about five minutes) against an installed library into target/bench-tables/peers/<label>, and render the report from it: just bench-tables-peers <library> <label>
bench-tables-peers library label:
    sh bench/tables/bench.sh peers library={{ library }} label={{ label }} out=target/bench-tables/peers
    just bench-tables-report target/bench-tables/peers/{{ label }}-peers

# Write the report of a run (the stem of its files) into the R8 user guide as the chapter benchmarks-tables.qmd, with the run's files as the guide's _data/bench-tables.jsonl and _data/bench-tables-meta.json
bench-tables-publish stem docs="~/Docs/docs-rtemis/src/r/r8":
    test -f "{{ stem }}.tables.jsonl"
    mkdir -p {{ docs }}/_data
    cp "{{ stem }}.tables.jsonl" {{ docs }}/_data/bench-tables.jsonl
    cp "{{ stem }}.tables.meta.json" {{ docs }}/_data/bench-tables-meta.json
    { printf -- '---\ntitle: "Table operations"\ncrossrefs-hover: false\n---\n\n<!-- Written by `just bench-tables-publish` from bench/tables/report.qmd in the R8 repository, where it is edited. -->\n'; awk '/^---$/ && n < 2 { n++; next } n >= 2 { print }' bench/tables/report.qmd; } > {{ docs }}/benchmarks-tables.qmd

# Render the report of a run of the table benchmark (the stem of its files) from bench/tables/report.qmd into a local HTML file under out
bench-tables-report stem out="target/bench-tables":
    test -f "{{ stem }}.tables.jsonl"
    mkdir -p {{ out }}
    R8_BENCH_STEM="$(cd "$(dirname '{{ stem }}')" && pwd)/$(basename '{{ stem }}')" R8_BENCH_PROGRESS="$PWD/target/bench-tables/progress" quarto render bench/tables/report.qmd --output-dir "$(cd {{ out }} && pwd)"
